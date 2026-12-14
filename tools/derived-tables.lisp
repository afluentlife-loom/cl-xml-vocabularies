;;;; tools/derived-tables.lisp — the two GENERATED tables under
;;;; src/spec-cohesion/, as ONE definition that their generator and their
;;;; freshness check both read.
;;;;
;;;; WHY THIS EXISTS. `sections-derived.lisp` and
;;;; `error-raise-sites-derived.lisp` each say GENERATED FILE, DO NOT
;;;; HAND-EDIT and name a `.sh` to re-run, and until 2026-08-31 nothing
;;;; re-ran either. That is the disease `tools/ontology-freshness-check
;;;; .lisp` exists for — but it enumerates artefacts under docs/, and
;;;; these are in src/, so it could not see them. What it could see were
;;;; the FALSE CLAIMS: `tools/section-anchor-check.lisp` and
;;;; `tools/spec-sections.sh` both asserted in prose that the freshness
;;;; gate covered `sections-derived.lisp`, and neither was ever true.
;;;;
;;;; WHY A SHARED DEFINITION RATHER THAN A SECOND RENDERER. Both .sh
;;;; scripts ASSEMBLED the artefact in shell: a run of `echo` lines for
;;;; the header, the `defparameter` opener, a loop of two transforms per
;;;; spec, a closer, a footer docstring. A Lisp renderer that reproduced
;;;; that header would be a SECOND COPY of it — the check meant to catch
;;;; drift would have planted a fresh source of it, and the first edit to
;;;; either header would have made the gate red for a reason that was the
;;;; gate's own fault. So the header, the enumeration, the row stylesheet
;;;; and the footer live HERE, once; the .sh calls `emit` and the check
;;;; calls `render`. This is the `run-all-audits` move from the
;;;; anchor-graph arc, where extracting the audit list stopped the checker
;;;; asserting a report it no longer described.
;;;;
;;;; WHY NOT IN cl-xml-vocabularies/spec-cohesion. That system is
;;;; `:depends-on ()` — deliberately, so the citation extractor can run
;;;; with no engine — and rendering these tables needs the whole XSLT
;;;; engine. tools/ is where a thing that needs the engine to describe
;;;; src/ belongs.
;;;;
;;;; WHAT THIS RETIRES. Both .sh scripts drove `bin/cl-xslt` and both
;;;; carried a caveat about it: "bin/cl-xslt IS A BUILD ARTEFACT and can
;;;; be older than the source." Rendering through the LOADED engine has no
;;;; binary to be stale, so the caveat goes with the code that needed it.
;;;;
;;;; RENDER TO A STREAM, NEVER IN PLACE. `render` takes a stream so the
;;;; freshness check can compare without writing: a gate must not mutate
;;;; the tree it judges, and a restore can land in the FASL's second
;;;; (feedback_restore_mtime_collision). `emit` is the thin wrapper that
;;;; opens the file — the only caller that writes anything.

(defpackage #:derived-tables
  (:use #:cl)
  (:export #:*tables* #:find-table #:render #:render-to-string #:emit
           #:table-path #:table-repair))

(in-package #:derived-tables)

(defparameter *tables*
  (list
   (list
    :path "src/types/b2-arith-derived.lisp"
    :repair "tools/b2-arith.sh"
    :semantic-xsl "specs/to-semantic-xhtml.xsl"
    :row-xsl "tools/b2-arith.xsl"
    :specs '(("xpath-31" . "xpath-rec31.xml"))
    :header
    '(";;;; b2-arith-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT."
      ";;;;"
      ";;;; XPath 3.1 appendix B.2's ARITHMETIC half, read out of the"
      ";;;; specification's own markup: for every (operator, operand type"
      ";;;; [, operand type]) the F&O function that implements it. A pair"
      ";;;; with no row is err:XPTY0004."
      ";;;;"
      ";;;; Re-generate with: tools/b2-arith.sh"
      ";;;;"
      ";;;; WHY THIS EXISTS. compare-table.lisp beside it has held B.2 as"
      ";;;; data since item 24 — but only the COMPARISON half. B.2 is ONE"
      ";;;; table declaring both, and the arithmetic half had no table, so"
      ";;;; the arithmetic dispatch had no way to ask the question."
      ";;;;"
      ";;;; Measured 2026-08-31: every datetime-arithmetic CLOS method in"
      ";;;; the engine specialises on the BASE class XPATH-DURATION, which"
      ";;;; admits all three duration types, where B.2 declares rows only"
      ";;;; for the two SUBTYPES and never for xs:duration itself. So"
      ";;;; `xs:date(\"1997-01-01\") + xs:duration(\"P1D\")` answered"
      ";;;; 1997-01-02 and `xs:time(\"08:01:23\") + xs:yearMonthDuration"
      ";;;; (\"P1Y\")` answered 08:01:23 — the time unchanged. Not a missing"
      ";;;; refusal, a WRONG ANSWER. 20 QT3 cases, one shape."
      ";;;;"
      ";;;; It lands in src/types/ beside compare-table.lisp for the reason"
      ";;;; fn-signatures.sh's header gives: the transcription goes where"
      ";;;; the dispatch that reads it lives, or there are two copies."
      ""
      "(in-package #:cl-xml-vocabularies/types)"
      ""
      "(defparameter +b2-arith+"
      "  '(")
    :footer
    '("   )"
      "  \"XPath 3.1 appendix B.2, arithmetic. (:binary (OPERATOR TYPE-A TYPE-B"
      "   FUNCTION RESULT) ...) and (:unary (OPERATOR OPERAND-TYPE FUNCTION"
      "   RESULT) ...), verbatim cell text. B2-ARITH-DEFINED-P is the reader;"
      "   the raw strings are kept so the artefact can be diffed against the"
      "   document rather than against someone's normalisation of it.\")"))
   (list
    :path "src/types/b2-arith-40-derived.lisp"
    :repair "tools/b2-arith.sh"
    :semantic-xsl "specs/to-semantic-xhtml.xsl"
    :row-xsl "tools/b2-arith.xsl"
    :specs '(("xpath-40" . "xpath-40.xml"))
    :header
    '(";;;; b2-arith-40-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT."
      ";;;;"
      ";;;; spec:xpath-40#id-arithmetic “Arithmetic Expressions”' two operator tables, read"
      ";;;; out of the tracked draft's markup by the stylesheet that reads"
      ";;;; XPath 3.1's appendix B.2 (b2-arith-derived.lisp): for every"
      ";;;; (operator, operand type [, operand type]) the F&O 4.0 function that"
      ";;;; implements it. A pair with no row is err:XPTY0004."
      ";;;;"
      ";;;; Re-generate with: tools/b2-arith.sh"
      ";;;;"
      ";;;; WHY A SECOND TABLE. 4.0 declares rows 3.1 does not — xs:duration"
      ";;;; times and divided by a number (spec:fn-40#func-multiply-duration-by-number “op:multiply-duration-by-number”, spec:fn-40#func-divide-duration-by-number “op:divide-duration-by-number”, PR 2628) —"
      ";;;; and spells the numeric family xs:numeric. B2-ARITH-BINARY-DEFINED-P"
      ";;;; asks this table where 4.0 is in force and +B2-ARITH+ elsewhere"
      ";;;; (afl-q4c Q2c, 2026-10-22)."
      ""
      "(in-package #:cl-xml-vocabularies/types)"
      ""
      "(defparameter +b2-arith-40+"
      "  '(")
    :footer
    '("   )"
      "  \"spec:xpath-40#id-arithmetic “Arithmetic Expressions”'s arithmetic tables. (:binary (OPERATOR TYPE-A TYPE-B"
      "   FUNCTION RESULT) ...) and (:unary (OPERATOR OPERAND-TYPE FUNCTION"
      "   RESULT) ...), verbatim cell text, as +B2-ARITH+ holds XPath 3.1's.\")"))
   (list
    :path "src/eval/stream-usages-derived.lisp"
    :repair "tools/stream-usages.sh"
    :semantic-xsl "specs/to-semantic-xhtml.xsl"
    :row-xsl "tools/stream-usages.xsl"
    :specs '(("xslt-30" . "xslt-rec30.xml"))
    :header
    '(";;;; stream-usages-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT."
      ";;;;"
      ";;;; XSLT 3.0 §19.8.9 `Classifying Calls to Built-In Functions', read"
      ";;;; out of the specification's own markup: for every built-in"
      ";;;; function, the operand usage of each argument (absorption,"
      ";;;; inspection, transmission, navigation), or the defaulted call it"
      ";;;; is equivalent to, or the section holding its special rules."
      ";;;;"
      ";;;; Re-generate with: tools/stream-usages.sh"
      ";;;;"
      ";;;; WHY THIS EXISTS. src/eval/stream-type.lisp — the typing kernel's"
      ";;;; streamability instantiation — landed 2026-09-07 with a hand-"
      ";;;; written subset of these proformas and NAVIGATION for the rest,"
      ";;;; which is the conservative side but also a copy that would drift."
      ";;;; XSLT 3.0 §19.8.9 is one list of one entry per function; this is that list."
      ";;;;"
      ";;;; Three row shapes, each keeping the entry's verbatim text last:"
      ";;;;   (:proforma   PREFIX LOCAL ARITY (USAGE...) TEXT)"
      ";;;;   (:equivalent PREFIX LOCAL ARITY (TARGET-ARG...) TEXT)"
      ";;;;       TARGET-ARG is \"x\" (a supplied argument, in order), \".\""
      ";;;;       (the context item) or \"/\" (the root); the target's own"
      ";;;;       proforma row is then applied."
      ";;;;   (:special    PREFIX LOCAL nil SECTION-ID TEXT)"
      ";;;;       the rules live in SECTION-ID of the XSLT 3.0 document;"
      ";;;;       stream-type.lisp dispatches on it and asserts every"
      ";;;;       listed id has a handler."
      ""
      "(in-package #:cl-xml-vocabularies/eval)"
      ""
      "(defparameter *derived-stream-usages*"
      "  '(")
    :footer
    '("   )"
      "  \"XSLT 3.0 §19.8.9, every built-in function's operand usages —"
      "   (KIND PREFIX LOCAL ARITY DETAIL TEXT) rows, TEXT the entry verbatim."
      "   STREAM-USAGE-ROWS is the reader; a function with no row here is"
      "   assessed with navigation and recorded as a decline.\")"))
   ;; spec:xslt-streaming-40#classifying-built-in-functions “Classifying Calls to Built-In Functions” (2026-10-17, the x86-64 Linux machine X41a): the same list in the
   ;; 4.0 document, by the same stylesheet; STREAM-USAGE-ROWS reads it
   ;; under the 4.0 version and the 3.0 one otherwise.
   (list
    :path "src/eval/stream-usages-40-derived.lisp"
    :repair "tools/stream-usages-40.sh"
    :semantic-xsl "specs/to-semantic-xhtml.xsl"
    :row-xsl "tools/stream-usages.xsl"
    ;; The current draft: pinned to 13 October 2026 by internal record of 2026-10-31 S2 until
    ;; the engine adopted the 28 October rows (fn:generate, fn:update, the
    ;; collection pair's options arity), internal record of 2026-11-04 S2-S3.
    :specs '(("xslt-streaming-40" . "xslt-streaming-40.xml"))
    :header
    '(";;;; stream-usages-40-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT."
      ";;;;"
      ";;;; spec:xslt-streaming-40#classifying-built-in-functions “Classifying Calls to Built-In Functions” `Classifying Calls to Built-In Functions',"
      ";;;; read out of the draft's own markup by tools/stream-usages.xsl — the"
      ";;;; 4.0 counterpart of stream-usages-derived.lisp (XSLT 3.0 §19.8.9),"
      ";;;; in its row shapes. 4.0 entries name a function once, at its"
      ";;;; greatest arity (optional parameters), not once per arity."
      ";;;;"
      ";;;; Re-generate with: tools/stream-usages-40.sh"
      ""
      "(in-package #:cl-xml-vocabularies/eval)"
      ""
      "(defparameter *derived-stream-usages-40*"
      "  '(")
    :footer
    '("   )"
      "  \"spec:xslt-streaming-40#classifying-built-in-functions “Classifying Calls to Built-In Functions”, every built-in function's operand usages —"
      "   (KIND PREFIX LOCAL ARITY DETAIL TEXT) rows, TEXT the entry verbatim."
      "   STREAM-USAGE-ROWS reads this table under the 4.0 version.\")"))
   ;; F&O 4.0 (2026-10-17, the x86-64 Linux machine X45a): the option names each function's
   ;; section describes, for spec:fn-40#options “Options”'s undescribed-key rule (FN::%OPTIONS-MAP).
   (list
    :path "src/fn/fn40-options-derived.lisp"
    :repair "tools/fn-options-40.sh"
    :semantic-xsl "specs/to-semantic-xhtml.xsl"
    :row-xsl "tools/fn-options-40.xsl"
    ;; Pinned to 13 October 2026 by internal record of 2026-10-31 S2 until the engine adopted
    ;; the collection pair's options, internal record of 2026-11-04 S2-S3. Pinned to 28 October
    ;; 2026 by internal record of 2026-11-15 S2, and the current draft again since internal record of 2026-11-16 S2:
    ;; the 11 November draft drops fn:build-uri's unc-path option (Issue
    ;; 3005 PR 3027), so a unc-path key on fn:build-uri is XPTY0004 by
    ;; spec:fn-40#options “Options”, and qt4tests 69636709's
    ;; fn-build-uri-020 / -023, which pass it, stay booked spec-correct.
    :specs '(("fn-40" . "functions-and-operators-40.xml"))
    :header
    '(";;;; fn40-options-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT."
      ";;;;"
      ";;;; F&O 4.0 ({draft}): every function section's"
      ";;;; options table, read out of the draft's own markup by"
      ";;;; tools/fn-options-40.xsl — one row per function, (LOCAL-NAME KEY …),"
      ";;;; the keys in the draft's order. fn:serialize's row is its parameter"
      ";;;; table."
      ";;;;"
      ";;;; Re-generate with: tools/fn-options-40.sh"
      ""
      "(in-package #:cl-xml-vocabularies/fn)"
      ""
      "(defparameter *derived-fn-options-40*"
      "  '(")
    :footer
    '("   )"
      "  \"F&O 4.0's described option names, per function: (LOCAL-NAME KEY …)."
      "   FN40-OPTION-NAMES is the reader; spec:fn-40#options “Options”'s check is %OPTIONS-MAP's.\")"))
   (list
    :path "src/spec-cohesion/sections-derived.lisp"
    :repair "tools/spec-sections.sh"
    :semantic-xsl "specs/to-semantic-xhtml.xsl"
    :row-xsl "tools/spec-sections.xsl"
    ;; The rows include LETTERED APPENDIX sections (A.2.3, H.1) since
    ;; internal record of 2026-11-10 (David's decision of 2026-11-10): the extractor reads "XQuery 3.1
    ;; A.2.3" after its section sign since internal record of 2026-11-10, and citation-targets
    ;; abstained on all 66 such citations of frozen Recommendations until
    ;; there was a row to judge them against. tools/section-anchor-check
    ;; reads the same sections by its own route.
    :specs '(("sparql-query" . "sparql-query-rec11.xml")
              ("fn-31" . "functions-and-operators-rec31.xml")
              ("fn-30" . "functions-and-operators-rec30.xml")
              ("fn-20" . "functions-and-operators-rec20.xml")
              ("xpath-31" . "xpath-rec31.xml")
              ("xquery-31" . "xquery-rec31.xml")
              ("ser-31" . "serialization-rec31.xml")
              ("xslt-30" . "xslt-rec30.xml")
              ("xslt-20" . "xslt-rec20.xml")
              ("rdf-xml" . "rdf-xml-rec11.xml")
              ("turtle" . "turtle-rec11.xml")
              ("xinclude-10" . "xinclude-rec10.xml")
              ("xpointer-framework" . "xptr-framework-rec03.xml")
              ("xpointer-element" . "xptr-element-rec03.xml")
              ("xpointer-xmlns" . "xptr-xmlns-rec03.xml")
              ;; Added 2026-09-05 (xlink-11-acquisition arc): acquired
              ;; ahead of any implementation, per the project's stated
              ;; XLink ecosystem goal. Same XHTML-already shape and
              ;; DOCTYPE-removal recipe as the XSD Parts, except the
              ;; retrieved file carried no XML declaration at all — see
              ;; specs/xlink-rec11.xml's own header for the exact edit.
              ("xlink-11" . "xlink-rec11.xml")
              ;; Added 2026-09-02, and they were TRACKED ALL ALONG. Both
              ;; documents have sat in specs/ since 2026-08-30 while their
              ;; citations went unresolved, because acquiring a document
              ;; and listing it HERE are two steps and only the first had
              ;; been taken. `citation-targets' is what said so: it
              ;; reports an unjudged citation with its reason, and these
              ;; two read "TRACKED but absent from the section-table
              ;; :specs list" — 52 citations unchecked for one line of
              ;; configuration apiece.
              ("xml-10" . "xml-10-rec5e.xml")
              ("xml-names" . "xml-names-rec3e.xml")
              ;; Added 2026-11-11 (internal record of 2026-11-11, decision of 2026-11-11): tracked since
              ;; 2026-10-15, keyed in *SPEC-META* with this row, so a
              ;; citation of its §5 / §6.1 has a row to resolve against.
              ("xml-names-11" . "xml-names11-rec2e.xml")
              ;; Added 2026-09-02. Both were named by citation-targets as
              ;; abstentions with no tracked document — 27 XSD citations
              ;; and 26 XDM ones going unjudged — which is what acquiring
              ;; them answers. XSD 1.1 is XHTML already and takes the
              ;; DOCTYPE-removal recipe; XDM 3.1 is the same
              ;; Saxon-generated HTML as the other 2017 RECs and goes
              ;; through spec-convert like them.
              ("xsd-11" . "xmlschema11-2-rec.xml")
              ("xdm-31" . "xpath-datamodel-rec31.xml")
              ;; Added 2026-09-04. Part 1 (Structures) — :xsd-11 has
              ;; always meant Part 2 (Datatypes); *SPEC-META* declared
              ;; :xsd-11-1 on 2026-09-03 (emptiable-groups) so a Part-1
              ;; citation would not be read against Part 2's row, but
              ;; it stayed untracked until now: 6 citations in
              ;; src/xsd/ quoted it by eye. Same XHTML-already shape
              ;; and DOCTYPE-removal recipe as Part 2.
              ("xsd-11-1" . "xmlschema11-1-rec.xml")
              ;; Added 2026-09-02, both XHTML already and both named by
              ;; citation-targets as abstentions with no tracked document.
              ("sparql-update" . "sparql-update-rec11.xml")
              ("xml-11" . "xml-11-rec2e.xml")
              ;; The largest remaining abstention, 20 citations that
              ;; already named this document correctly.
              ("xpath-20" . "xpath-rec20-2e.xml")
              ;; The third project document, cited three times by name.
              ("static-typing-scope" "docs/static-typing-scope.md"
                                     :markdown-headings)
              ;; The one non-W3C document, and the one that does not go
              ;; through to-semantic-xhtml.xsl — see
              ;; SPEC-ENTRY-SEMANTIC-XSL and the {xml-fix} header in
              ;; specs/rfc3986.xml.
              ("rfc-3986" "rfc3986.xml" "specs/to-semantic-rfc.xsl")
              ;; RELAX NG, added 2026-09-30: the four OASIS Committee
              ;; Specifications, DocBook-XSL output — the third document
              ;; generation, indexed by specs/to-semantic-docbook.xsl.
              ("relaxng" "relaxng-spec-20011203.xml" "specs/to-semantic-docbook.xsl")
              ("relaxng-compact" "relaxng-compact-20021121.xml" "specs/to-semantic-docbook.xsl")
              ("relaxng-dtd-compat" "relaxng-compatibility-20011203.xml" "specs/to-semantic-docbook.xsl")
              ("relaxng-xsd" "relaxng-xsd-20010907.xml" "specs/to-semantic-docbook.xsl")
              ;; The first PROJECT document, and the first source that is
              ;; not XML at all — see MARKDOWN-SECTION-SKELETON.
              ("scaffold-mutation" "docs/scaffold-mutation-spec.md"
                                   :markdown-headings)
              ;; The second project document, cited from ten files. Its
              ;; sections are §0-§33 in one sequence written two ways —
              ;; see MARKDOWN-HEADING.
              ("typing-rung-scope" "docs/typing-rung-scope.md"
                                   :markdown-headings)
              ;; The 4.0 generation, added 2026-09-20. Same
              ;; Saxon-family shape as the 2017 RECs, so the default
              ;; semantic stylesheet reads them unchanged — measured
              ;; when they were acquired (XPath 4.0: 250 headings in,
              ;; 250 out, 240 section[@id]).
              ;;
              ;; These are the first DERIVED section tables for
              ;; documents that MOVE. That is exactly why they are
              ;; derived rather than curated: when the draft is
              ;; re-retrieved the table is regenerated from it, and
              ;; `ontology-freshness' reds if it was not. A curated
              ;; table of a moving document's sections would go quietly
              ;; stale, which is the failure mode *SECTION-TITLES*'
              ;; own docstring records from the era before deriving.
              ;; FIVE OF SIX. XDM 4.0 is deliberately absent, and the
              ;; reason is a defect in the DRAFT that this registration
              ;; found: tools/spec-sections.xsl refused it with
              ;;
              ;;   xdm-40 has 126 numbered sections but only 121
              ;;   distinct numbers — the number-to-anchor map is not
              ;;   a function
              ;;
              ;; and the five collisions are 7.4.3.1 and its four
              ;; children 7.4.3.1.1 .. 7.4.3.1.4, each appearing twice:
              ;; a subtree numbered twice in the current draft. `§7.4.3.1
              ;; of XDM 4.0' therefore does not denote, and a table
              ;; built anyway would resolve citations to whichever
              ;; heading came first — the silently-ambiguous map that
              ;; assertion exists to refuse.
              ;;
              ;; This is what a moving document looks like, and the
              ;; right response is to wait rather than to weaken the
              ;; guard. XDM 4.0 stays NAMEABLE (it is in *SPEC-META* and
              ;; *DECLARED-DOCUMENTS*, so a citation to it resolves to
              ;; the right document) and is not yet citable BY SECTION
              ;; NUMBER; a citation that tries will be reported, which
              ;; is the honest answer until upstream renumbers.
              ("xpath-40" . "xpath-40.xml")
              ("xquery-40" . "xquery-40.xml")
              ("xslt-40" . "xslt-40.xml")
              ("xslt-streaming-40" . "xslt-streaming-40.xml")
              ("fn-40" . "functions-and-operators-40.xml")
              ("ser-40" . "serialization-40.xml")
              ;; internal record of 2026-12-01: tracked since internal record of 2026-11-30's manifest and cited
              ;; ~200 times as "XQUF 3.0", which read as 1.0 until then
              ("xquf-30" . "xquery-update-30-note20170124.xml")
              ;; internal record of 2026-12-08 (decision of 2026-12-08): the RDF / SPARQL 1.2 drafts
              ;; internal record of 2026-12-08 tracked, current revisions as the 4.0 drafts'
              ;; rows are. Current ReSpec, native <section id> with the
              ;; heading in a div.header-wrapper; tools/spec-sections.xsl
              ;; reads a section's first DESCENDANT heading, so the default
              ;; semantic stylesheet and it read them unchanged — measured,
              ;; every number a function of its anchor in all nine.
              ("rdf12-concepts" . "rdf12-concepts.xml")
              ("rdf12-n-triples" . "rdf12-n-triples.xml")
              ("rdf12-n-quads" . "rdf12-n-quads.xml")
              ("rdf12-turtle" . "rdf12-turtle.xml")
              ("rdf12-trig" . "rdf12-trig.xml")
              ("sparql12-query" . "sparql12-query.xml")
              ("sparql12-update" . "sparql12-update.xml")
              ("sparql12-results-json" . "sparql12-results-json.xml")
              ("sparql12-results-xml" . "sparql12-results-xml.xml")
              ;; internal record of 2026-12-08 (decision of 2026-12-08): the two SPARQL 1.1 result-format
              ;; RECs specs/to-semantic-xhtml.xsl did not section until it
              ;; learned old ReSpec's div.section (CSV/TSV) and flat
              ;; headings with the id on a text-bearing <a> (Results XML)
              ("sparql-results-xml" . "sparql-results-xml-rec2e.xml")
              ("sparql-results-csv-tsv" . "sparql-results-csv-tsv-rec11.xml")
              ;; internal record of 2026-12-08 (decision of 2026-12-08): OWL 2 Profiles, MediaWiki's flat
              ;; headings each after an empty <a id>, sectioned since
              ;; to-semantic-xhtml.xsl's carrier table has the row for them
              ;; (empty-anchor-before). §7's id-bearing div is the one place
              ;; it does not reach (the plan's record)
              ("owl2-profiles" . "owl2-profiles-rec2e.xml"))
    :header
    '(";;;; sections-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT."
      ";;;;"
      ";;;; The section table of every tracked W3C document that has a spec"
      ";;;; key: (section-number anchor title), read straight out of the"
      ";;;; document rather than curated by hand."
      ";;;;"
      ";;;; Re-generate with: tools/spec-sections.sh"
      ";;;;"
      ";;;; WHY THIS EXISTS. The hand-curated *SECTION-TITLES* it replaces"
      ";;;; was measured on 2026-08-30, the day a tracked document first made"
      ";;;; it checkable: of 29 entries that could be checked, SIX were right,"
      ";;;; and eight anchors were invented — plausible ids that read like the"
      ";;;; entry title and appear nowhere in the document. Deriving replaces"
      ";;;; 34 hand-written entries with 1220 read ones."
      ""
      "(in-package #:cl-xml-vocabularies/spec-cohesion)"
      ""
      "(defparameter *derived-section-titles*"
      "  '(")
    :footer
    '("   )"
      "  \"Alist of spec-key -> list of (NUMBER ANCHOR TITLE), derived from the"
      "   tracked document. Authoritative for the specs it covers; *SECTION-TITLES*"
      "   remains for specs with no tracked document.\")"))
   (list
    :path "src/spec-cohesion/error-raise-sites-derived.lisp"
    :repair "tools/error-raise-sites.sh"
    :semantic-xsl "specs/to-semantic-xhtml.xsl"
    :row-xsl "tools/error-raise-sites.xsl"
    :specs '(("fn-31" . "functions-and-operators-rec31.xml")
              ("xpath-31" . "xpath-rec31.xml")
              ("xquery-31" . "xquery-rec31.xml")
              ("ser-31" . "serialization-rec31.xml"))
    :header
    '(";;;; error-raise-sites-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT."
      ";;;;"
      ";;;; For each error code, the SECTIONS of the tracked document that"
      ";;;; mention it — read out of the markup, not curated."
      ";;;;"
      ";;;; Re-generate with: tools/error-raise-sites.sh"
      ";;;;"
      ";;;; WHY THIS EXISTS. The QT3 skip ledgers name an error code per"
      ";;;; case, and tools/qt3-gap-anchors.lisp joins each to `ERR<code>` —"
      ";;;; the error LIST, which says what a code MEANS. A skip ledger"
      ";;;; records a refusal the engine does not perform, and a refusal is"
      ";;;; a RULE. Measured 2026-08-30 on XPTY0004, the largest bucket"
      ";;;; (106 of 259 declared missing refusals): XPath 3.1 raises it in"
      ";;;; THIRTEEN sections, so no single section is \"the rule for the"
      ";;;; code\" and picking one would be a confident wrong pointer."
      ";;;;"
      ";;;; ROW SHAPE"
      ";;;;   (CODE DEFINING-SECTION LINKED-SITES UNLINKED-SITES)"
      ";;;; where each SITES element is ((section-anchor . mentions) ...)."
      ";;;; DEFINING-SECTION is the section holding the `ERR<code>` anchor,"
      ";;;; or NIL when this document does not define the code. Anchors join"
      ";;;; to *DERIVED-SECTION-TITLES* for number and title; this table"
      ";;;; deliberately carries neither, so there is one place to be wrong."
      ";;;;"
      ";;;; LINKED vs UNLINKED is the document linking the mention to its own"
      ";;;; error-list entry, or not. Unlinked is NOT residue: it is how a"
      ";;;; mention of ANOTHER document than the one defining the code looks,"
      ";;;; and it is where XPath 3.1 states FORG0006 (§2.4.3 Effective"
      ";;;; Boolean Value — the rule behind the second-largest QT3 bucket)."
      ";;;; It is also how an error-list entry naming itself looks, which is"
      ";;;; why DEFINING-SECTION is carried: the consumer separates them."
      ""
      "(in-package #:cl-xml-vocabularies/spec-cohesion)"
      ""
      "(defparameter *derived-error-raise-sites*"
      "  '(")
    :footer
    '("   )"
      "  \"Alist of spec-key -> list of (CODE DEFINING-SECTION LINKED UNLINKED),"
      "   derived from the tracked document. Covers the four tracked specs that"
      "   use the `err:CODE` markup convention; see tools/error-raise-sites.sh"
      "   for the ones that do not and why.\")"))
   (list
    :path "src/eval/fn-signatures-derived.lisp"
    :repair "tools/fn-signatures.sh"
    :semantic-xsl "specs/to-semantic-xhtml.xsl"
    :row-xsl "tools/fn-signatures.xsl"
    ;; ONE SPEC, and that is a MEASUREMENT rather than a scoping
    ;; choice: XPath 3.1 and XQuery 3.1 were both run through this
    ;; stylesheet on 2026-08-31 and carry ZERO `class="proto"`
    ;; elements. F&O is where signatures live.
    :specs '(("fn-31" . "functions-and-operators-rec31.xml"))
    :header
    '(";;;; fn-signatures-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT."
      ";;;;"
      ";;;; Every function signature F&O 3.1 declares, read out of the"
      ";;;; document's own markup: (PREFIX LOCAL ARITY VARARGS-P RETURN-TYPE"
      ";;;; SECTION-ANCHOR CONTEXT-ITEM-MUST-BE-NODE-P (ARG-TYPE ...))."
      ";;;;"
      ";;;; Re-generate with: tools/fn-signatures.sh"
      ";;;;"
      ";;;; WHY THIS EXISTS. XPath 3.1 §3.1.5.2 turns (argument value,"
      ";;;; expected SequenceType) into a converted value or err:XPTY0004,"
      ";;;; and CONVERT-FN-VALUE in src/eval/eval.lisp has implemented that"
      ";;;; arrow — cardinality check included — since long before this"
      ";;;; table. What it never had was the EXPECTED TYPE: a call to a"
      ";;;; built-in has no declared SequenceType anywhere in the engine, so"
      ";;;; the three doors most calls arrive through (EVAL-FUNCTION-CALL,"
      ";;;; APPLY-NAMED-FUNCTION, EVAL-NAMED-FN-REF) could only consult"
      ";;;; *FN-ARG-CONVENTIONS*, a hand-curated alist of coarse keywords"
      ";;;; whose default — :atomic — converts and never refuses."
      ";;;;"
      ";;;; That table's own conformance guard records two bug classes that"
      ";;;; kept regenerating BECAUSE it was hand-curated (node-atomization"
      ";;;; 2026-06-12; :atomic-doesn't-cast 2026-08-26, where \"a manifest"
      ";;;; row that stops short does not read as a gap; it reads as a"
      ";;;; pass\"). A derived table retires the class: a position nobody"
      ";;;; thought about still carries F&O's declared type."
      ";;;;"
      ";;;; THE POPULATION IS 402, NOT 493. F&O 3.1 carries 493"
      ";;;; proto-CLASSED elements — 402 <div> plus 91 <table>, and every"
      ";;;; one of the 91 tables is nested inside its own wrapper div,"
      ";;;; because a table is the layout a LONG signature gets rather than"
      ";;;; a signature of its own. The stylesheet asserts that partition"
      ";;;; and two more; see tools/fn-signatures.xsl for the three separate"
      ";;;; ways this one markup convention silently loses rows."
      ";;;;"
      ";;;; NOTHING IS FILTERED HERE, and the PREFIX is carried so the"
      ";;;; consumer can. Only fn/math/map/array are callable by name and"
      ";;;; so subject to the function conversion rules; op: are operator"
      ";;;; functions (§3.5's door), xs: are constructor functions"
      ";;;; (§3.14.2's door), eg: are F&O §14's non-normative examples, and"
      ";;;; three fn: rows under `func-signatures` are F&O §1.4's NOTATION"
      ";;;; being explained rather than functions that exist."
      ";;;;"
      ";;;; ARG-TYPEs are SequenceType strings exactly as the document"
      ";;;; writes them. They are parsed into the engine's own"
      ";;;; (:SEQ-TYPE ...) IR by the engine's own XPath parser — there is"
      ";;;; no second grammar here to drift from the first."
      ""
      "(in-package #:cl-xml-vocabularies/eval)"
      ""
      "(defparameter *derived-fn-signatures*"
      "  '(")
    :footer
    '("   )"
      "  \"Alist of spec-key -> list of (PREFIX LOCAL ARITY VARARGS-P RETURN-TYPE"
      "   SECTION-ANCHOR CONTEXT-ITEM-MUST-BE-NODE-P (ARG-TYPE ...)), derived from"
      "   the tracked F&O document. CONTEXT-ITEM-MUST-BE-NODE-P is a MEASUREMENT —"
      "   does this signature's section carry the sentence \\\"If the context item is"
      "   not a node, type error [err:XPTY0004]\\\", which fifteen sections carry"
      "   verbatim and identically — never the rule; see tools/fn-signatures.xsl for"
      "   the two weaker tests it replaced and what each of them got wrong, and"
      "   BUILD-FN-SIGNATURE-INDEX for the composition that turns it into a rule."
      "   SECTION-ANCHOR joins to *DERIVED-SECTION-TITLES* for number and title;"
      "   this table deliberately carries neither, so there is one place to be"
      "   wrong. Consumed by FN-SIGNATURE-FOR, which filters to the"
      "   callable-by-name prefixes.\")"))
   (list
    :path "src/eval/fn-signatures-40-derived.lisp"
    :repair "tools/fn-signatures-40.sh"
    :semantic-xsl "specs/to-semantic-xhtml.xsl"
    :row-xsl "tools/fn-signatures-40.xsl"
    ;; ONE SPEC, for the same measured reason as the 3.1 table above:
    ;; F&O is where signatures live. XPath 4.0 and XQuery 4.0 were run
    ;; through this stylesheet on 2026-09-20 and carry ZERO
    ;; `class="proto"` elements, exactly as their 3.1 predecessors did.
    ;; The current draft: pinned to 13 October 2026 by internal record of 2026-10-31 S2 until
    ;; the engine adopted the 28 October rows (fn:generate, fn:update, the
    ;; collection pair's options arity, three parameter types widened from
    ;; xs:positiveInteger / xs:nonNegativeInteger to xs:integer), internal record of 2026-11-04
    ;; S2-S3.
    :specs '(("fn-40" . "functions-and-operators-40.xml"))
    :header
    '(";;;; fn-signatures-40-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT."
      ";;;;"
      ";;;; Every function signature F&O 4.0 declares, read out of the"
      ";;;; document's own markup: (PREFIX LOCAL DECLARED-ARITY MIN-ARITY"
      ";;;; VARARGS-P RETURN-TYPE SECTION-ANCHOR (ARG ...)), where each ARG"
      ";;;; is (DECLARED-TYPE DEFAULT-P DEFAULT-ON-EMPTY-P DEFAULT-EXPR NAME),"
      ";;;; NAME the parameter's name as F&O declares it, without its `$' —"
      ";;;; what a keyword argument is matched against (2026-10-12)."
      ";;;;"
      ";;;; Re-generate with: tools/fn-signatures-40.sh"
      ";;;;"
      ";;;; NOT THE 3.1 SHAPE, AND IT CANNOT BE. F&O 4.0 declares DEFAULT"
      ";;;; VALUES — 196 of them over 171 of the 386 signatures — so arity"
      ";;;; is a RANGE: fn:slice declares four arguments, three with"
      ";;;; defaults, and is callable at arity 1 to 4. A single ARITY"
      ";;;; column cannot say that, and a column that silently means"
      ";;;; something different in two tables is worse than two shapes."
      ";;;; MIN-ARITY is well defined only because defaults are contiguous"
      ";;;; from the right in all 386, which the stylesheet asserts rather"
      ";;;; than assumes."
      ";;;;"
      ";;;; THERE IS NO CONTEXT-ITEM COLUMN, and its absence is a gain."
      ";;;; The 3.1 table carries CONTEXT-ITEM-MUST-BE-NODE-P, a"
      ";;;; measurement of whether a section states one verbatim sentence,"
      ";;;; arrived at after two weaker tests. THAT SENTENCE OCCURS ZERO"
      ";;;; TIMES IN F&O 4.0 — the terminology is now \"context value\" —"
      ";;;; so carrying the test over would have emitted NIL for every"
      ";;;; function, which in that column is a refusal silently not made."
      ";;;; 4.0 states the defaulting IN THE SIGNATURE instead: 75"
      ";;;; arguments declare the default expression `.`, covering exactly"
      ";;;; the fifteen sections the 3.1 sentence found, and"
      ";;;; fn:string-length declares `fn:string(.)` rather than `.` —"
      ";;;; precisely the correction tools/fn-signatures.xsl records making"
      ";;;; by hand. DEFAULT-EXPR is that declaration, verbatim."
      ";;;;"
      ";;;; NO CONSUMER YET, AND SO NOT AN ASDF COMPONENT. This table"
      ";;;; landed with the corpus (2026-09-20) as the foundation the 4.0"
      ";;;; stages read; the engine's function-call door still types calls"
      ";;;; from the 3.1 table alone. It is gated for FRESHNESS here, so it"
      ";;;; cannot drift from the document in the meantime, and it joins"
      ";;;; the build on the day something reads it — adding it sooner"
      ";;;; would load 386 rows into every image for nothing."
      ";;;;"
      ";;;; NOTHING IS FILTERED, and the PREFIX is carried so the consumer"
      ";;;; can: 239 fn:, 50 xs:, 32 array:, 30 op:, 18 math:, 15 map: and"
      ";;;; 2 eg:, plus three rows under the notation section that are"
      ";;;; F&O's own worked example of how to read a signature."
      ""
      "(in-package #:cl-xml-vocabularies/eval)"
      ""
      "(defparameter *derived-fn-signatures-40*"
      "  '(")
    :footer
    '("   )"
      "  \"Alist of spec-key -> list of (PREFIX LOCAL DECLARED-ARITY MIN-ARITY"
      "   VARARGS-P RETURN-TYPE SECTION-ANCHOR (ARG ...)), derived from the"
      "   tracked F&O 4.0 draft; each ARG is (DECLARED-TYPE DEFAULT-P"
      "   DEFAULT-ON-EMPTY-P DEFAULT-EXPR NAME), DEFAULT-EXPR being the expression"
      "   the document writes after `:=` or NIL when the argument is required,"
      "   NAME the declared parameter name without its `$'."
      "   MIN-ARITY is DECLARED-ARITY minus the trailing run of defaulted"
      "   arguments; tools/fn-signatures-40.xsl asserts that run IS trailing."
      "   SECTION-ANCHOR joins to *DERIVED-SECTION-TITLES* for number and"
      "   title, so this table carries neither and there is one place to be"
      "   wrong. See tools/fn-signatures-40.xsl for the four markup changes"
      "   from 3.1, three of which are silent under the 3.1 selects.\")"))
   (list
    :path "src/eval/fn-records-40-derived.lisp"
    :repair "tools/fn-records-40.sh"
    :semantic-xsl "specs/to-semantic-xhtml.xsl"
    :row-xsl "tools/fn-records-40.xsl"
    ;; Pinned to 13 October 2026 by internal record of 2026-10-31 S2 until the engine adopted
    ;; location-record's and parsed-csv-structure-record's xs:integer
    ;; fields, internal record of 2026-11-04 S2-S3. Pinned to 28 October 2026 by internal record of 2026-11-15 S2,
    ;; and the current draft again since internal record of 2026-11-16 S2: the 11 November
    ;; draft prefixes the record names five field types refer to (`fn() as
    ;; fn:random-number-generator-record'), which EVAL::%BUILTIN-RECORD-FIELD-TYPE
    ;; had read in the fn namespace already, so no parsed type moves.
    :specs '(("fn-40" . "functions-and-operators-40.xml"))
    :header
    '(";;;; fn-records-40-derived.lisp — GENERATED FILE, DO NOT HAND-EDIT."
      ";;;;"
      ";;;; F&O 4.0's BUILT-IN NOMINAL RECORD TYPES, read out of the"
      ";;;; document's own markup by tools/fn-records-40.xsl: Appendix C"
      ";;;; enumerates them, each linked section defines one, (PREFIX LOCAL"
      ";;;; SECTION-ANCHOR ((FIELD-NAME DECLARED-TYPE) ...)), fields in the"
      ";;;; order the section's table declares them. DECLARED-TYPE is the"
      ";;;; `Type:' text verbatim, a SequenceType that may name another of"
      ";;;; these records. Read by EVAL::BUILTIN-RECORD-TYPES (issue #20"
      ";;;; call 1, 2026-10-19)."
      ";;;;"
      ";;;; Re-generate with: tools/fn-records-40.sh"
      ""
      "(in-package #:cl-xml-vocabularies/eval)"
      ""
      "(defparameter *derived-fn-records-40*"
      "  '(")
    :footer
    '("   )"
      "  \"Alist of spec-key -> list of (PREFIX LOCAL SECTION-ANCHOR ((FIELD"
      "   DECLARED-TYPE) ...)), one row per built-in record type F&O 4.0's"
      "   Appendix C lists, derived from the tracked draft by"
      "   tools/fn-records-40.xsl.\")")))
  "The derived tables, one plist each. :HEADER and :FOOTER are the exact
   lines the shell generators used to `echo`, moved here verbatim so there
   is ONE copy; :SPECS is the enumeration, (spec-key . tracked-filename)
   against specs/; :ROW-XSL is the stylesheet that turns one semantic
   document into the rows for one spec.

   sections-derived.lisp — The ENUMERATION. A spec appears here when it has BOTH a
     tracked document and a spec key in *SPEC-META*; THIRTY-FOUR do
     today (2026-10-09), of THIRTY-FIVE tracked spec documents. The one
     left out is xpath-datamodel-40, held back for the reason given at its
     place in the list. Until 2026-10-09 xslt-lcwd30, the XSLT 3.0 Last
     Call Working Draft, was a second: it shared :xslt-30 with the
     Recommendation and so could not key a table of its own, and it has
     since left specs/.

     (tools/spec-sections.sh said \"four ... Six\" until 2026-08-30 and had
     been wrong for a while: keys were added for F&O 2.0/3.0,
     Serialization 3.1, XQuery 3.1 and XSLT 2.0 without it being updated.
     Counted from the two lists rather than trusted, which is the only way
     a prose count stays true — and the count now lives beside the list it
     counts.)

   error-raise-sites-derived.lisp — The ENUMERATION, and it is SHORTER than the sections table's
     fifteen on purpose. A document appears here when it spells its error
     codes with the `err:CODE` convention. Four tracked documents do. The
     rest are named rather than dropped:

       xslt-rec30, xslt-rec20   352 XTDE/XTSE mentions between them,
                                spelled `[ERR XTDE1450]`, zero `err:`. A
                                second extraction, not a longer list here.
       sparql-query, rdf-xml,   no error codes of this shape at all.
       turtle, xinclude-10,
       the three xptr specs,
       xml-10, xml-names

     The generator is silent about none of them: this docstring is the
     list, and the artefact's header repeats the counts the run measured.

   fn-signatures-derived.lisp — The ENUMERATION is ONE document, and that is a MEASUREMENT.
     F&O 3.1 declares 402 signatures as `class=\"proto\"` markup; XPath 3.1
     and XQuery 3.1 were run through the same stylesheet on 2026-08-31 and
     carry ZERO. So the shortest list here is not a scoping decision to
     revisit — it is where the specification puts signatures.

     It also lands under src/eval/ rather than src/spec-cohesion/, unlike
     the two above: spec-cohesion is `:depends-on ()` so the citation
     extractor runs with no engine, and this table's consumer is the
     engine's function-call door. Same move as B.2 in
     src/types/compare-table.lisp — a transcription goes where the
     dispatch that reads it lives, or there are two copies of it.")

(defun sym (name package)
  (let ((p (find-package package))) (and p (find-symbol name p))))

(defun repo-file (rel)
  (merge-pathnames rel (asdf:system-source-directory :cl-xml-vocabularies)))

(defun table-path (table) (getf table :path))
(defun table-repair (table) (getf table :repair))

(defun find-table (path)
  "The table whose :PATH is PATH, or NIL."
  (find path *tables* :key #'table-path :test #'string=))

(defun source-file (name)
  "NAME as a pathname: repo-relative when it carries a directory, else
   relative to specs/. Every W3C document here is a bare filename in
   specs/; a PROJECT document lives where it lives, and writing
   `docs/scaffold-mutation-spec.md' is clearer than a `../' escape from a
   directory it was never in."
  (if (find #\/ name) (repo-file name) (merge-pathnames name "specs/")))

(defun github-heading-slug (text)
  "TEXT as a GitHub heading anchor: down-cased, everything that is not
   alphanumeric / space / hyphen / UNDERSCORE removed, spaces then
   becoming hyphens.

   The underscore is not a detail. Written without it, this document's
   `## 11. Corrections to backlog_scaffold_mutation.md' slugged to
   `...-backlogscaffoldmutationmd\' — a plausible-looking anchor that
   resolves to nothing, which is precisely the failure mode the curated
   table was retired for. Caught by reading the emitted rows rather than
   the count.

   THIS IS THE ONE PART OF THE MARKDOWN PRODUCER THAT IS NOT READ OUT OF
   THE DOCUMENT. A markdown heading has no id to extract — the anchor is
   computed by whatever renders it — so this reproduces the documented
   GitHub rule rather than observing an anchor. It is deterministic and
   its output is asserted UNIQUE per document by the row stylesheet's own
   refusal, but nothing here checks it against a renderer, and that is
   worth saying out loud in a corpus whose curated anchors were once
   measured as eight-out-of-twenty invented."
  (let ((out (make-string-output-stream)))
    (loop for c across (string-downcase text)
          do (cond ((or (alphanumericp c) (char= c #\-) (char= c #\_))
                    (write-char c out))
                   ((char= c #\Space) (write-char #\- out))))
    (get-output-stream-string out)))

(defun xml-escape (s)
  (with-output-to-string (o)
    (loop for c across s
          do (case c (#\& (write-string "&amp;" o))
                     (#\< (write-string "&lt;" o))
                     (#\> (write-string "&gt;" o))
                     (t (write-char c o))))))

(defun markdown-section-skeleton (path)
  "The section[@id]/hN skeleton of a NUMBERED markdown document, as a
   string, in the shape tools/spec-sections.xsl consumes.

   THE THIRD PRODUCER FOR ONE CONTRACT, and the first written in Lisp
   rather than XSLT — because the source is not XML and a stylesheet
   cannot read it. specs/to-semantic-xhtml.xsl raises the W3C generator's
   div soup, specs/to-semantic-rfc.xsl raises an RFC's <pre> headings,
   and this raises `### 4.1 Title'. All three hand the SAME
   //section[@id] with an hN to the same row stylesheet, which is why the
   artefact has one definition and not three.

   HEADINGS INSIDE FENCED CODE BLOCKS ARE SKIPPED. A design document
   full of examples will eventually contain a line starting with `#',
   and a section table that silently gained one would be very hard to
   see. Measured on scaffold-mutation-spec.md: one fenced block, no
   headings in it — so the guard is inert today and is here for the day
   it is not.

   Only NUMBERED headings are emitted, matching what the row stylesheet
   keeps: an unnumbered heading has nothing a §-citation could name."
  (with-output-to-string (out)
    (write-string "<html xmlns=\"http://www.w3.org/1999/xhtml\"><body>" out)
    (with-open-file (s path :external-format :utf-8)
      (let ((fenced nil))
        (loop for line = (read-line s nil nil)
              while line
              do (cond
                   ((and (>= (length line) 3) (string= "```" (subseq line 0 3)))
                    (setf fenced (not fenced)))
                   (fenced)
                   (t
                    (multiple-value-bind (level number title) (markdown-heading line)
                      (when number
                        (format out "<section id=\"~A\"><h~D>~A ~A</h~D></section>"
                                (xml-escape (github-heading-slug
                                             (format nil "~A ~A" number title)))
                                level (xml-escape number) (xml-escape title)
                                level))))))))
    (write-string "</body></html>" out)))

(defparameter +section-sign+ (code-char #x00A7))

(defun markdown-heading (line)
  "(values LEVEL NUMBER TITLE) for `#### 4.6.1 Per-run borrows', else NIL.
   The number's trailing dot is optional and dropped: this document writes
   `## 4. The model' and `### 4.1 Records', mixed, exactly as ReSpec does."
  (let ((i 0) (n (length line)))
    (loop while (and (< i n) (char= (char line i) #\#)) do (incf i))
    (when (and (plusp i) (<= i 6) (< i n) (char= (char line i) #\Space))
      (let* ((rest (string-left-trim " " (subseq line i)))
             ;; A LEADING SECTION SIGN IS PART OF THE NUMBER, not decoration.
             ;; docs/typing-rung-scope.md writes `## 13. Title' for its first
             ;; twenty-one sections and `## §29. Title' for the thirteen after
             ;; — one continuous sequence, two spellings, no number claimed by
             ;; both. Rejecting the second spelling made 13 of its 34 sections
             ;; invisible, and a section table that is silently short is worse
             ;; than one that refuses.
             (rest (if (and (plusp (length rest)) (char= (char rest 0) +section-sign+))
                       (subseq rest 1)
                       rest))
             (sp (position #\Space rest)))
        (when sp
          (let* ((tok (string-right-trim "." (subseq rest 0 sp)))
                 ;; AND `bis'/`ter' IS PART OF THE NUMBER, for the same
                 ;; reason the section sign above is. They name an
                 ;; INSERTED section — the drafting convention that
                 ;; lets 14bis sit between 14 and 15 without
                 ;; renumbering what follows — so a heading that
                 ;; carries one is numbered, not prose.
                 ;;
                 ;; Measured 2026-09-22: docs/scaffold-mutation-spec.md
                 ;; §14bis's ten decisions had no headings at all, and
                 ;; the twenty citations of them resolved instead to
                 ;; `## 14. Vocabulary' — a DIFFERENT SECTION, silently,
                 ;; because FIND-SECTION-REFS stopped at the first
                 ;; letter too. Promoting the ten bold leads to
                 ;; headings is the repair this file's sibling ledger
                 ;; already prescribes ("drained by editing the
                 ;; document, not the citations", 2026-09-03), and it
                 ;; only works if the number is read whole.
                 (probe (let ((s tok))
                          (dolist (suffix '("bis" "ter") s)
                            (loop for at = (search suffix s :test #'char-equal)
                                  while at
                                  do (setf s (concatenate 'string
                                                          (subseq s 0 at)
                                                          (subseq s (+ at (length suffix))))))))))
            (when (and (plusp (length probe))
                       (every (lambda (c) (or (digit-char-p c) (char= c #\.))) probe)
                       (digit-char-p (char tok 0)))
              (values i tok (string-trim " " (subseq rest sp))))))))))

(defun spec-entry-key (entry)
  "The spec key of a :SPECS entry — `(KEY . FILE)` or `(KEY FILE XSL)`."
  (car entry))

(defun spec-entry-file (entry)
  "The specs/ filename of a :SPECS entry, in either spelling."
  (if (consp (cdr entry)) (second entry) (cdr entry)))

(defun spec-entry-semantic-xsl (entry)
  "A per-spec semantic stylesheet, or NIL to use the table's own.

   Added 2026-09-02 with RFC 3986, the first document here whose SHAPE
   `specs/to-semantic-xhtml.xsl` does not fit — an RFC is one <pre> of
   plain text with headings as span[@class='hN'], where that stylesheet
   expects the W3C generator's div soup. The table's :SEMANTIC-XSL is
   still the default and fifteen of the sixteen section-table entries
   use it; this is the seam for the ones that cannot.

   THE OVERRIDE IS PER SPEC AND NOT PER TABLE because the ROW stylesheet
   is what defines the artefact, and it is unchanged: RFC 3986's sections
   reach `tools/spec-sections.xsl` through the same `//section[@id]`
   contract as every W3C document. A second table would have duplicated
   the header, footer and enumeration for a difference of one stylesheet.

   The dotted spelling `(KEY . FILE)` stays legal and untouched, so no
   existing entry moved to gain a field it does not use."
  (and (consp (cdr entry)) (third entry)))

(defun spec-draft-status (file)
  "The status line of the tracked draft FILE (specs/FILE) as the draft
   states it — what its `w3c-doctype' anchor heads, `W3C Editor's Draft 13
   October 2026', less the `W3C ' — as tools/xslt-cli.lisp's %DRAFT-STATUS
   reads it. Signals when the draft states none: a header must not guess."
  ;; SOURCE-FILE, so a table pinned to a superseded revision
  ;; (specs/drafts/STEM-YYYYMMDD.xml, internal record of 2026-10-31) states THAT draft's date
  (let* ((text (uiop:read-file-string (source-file file) :external-format :utf-8))
         (anchor "<a id=\"w3c-doctype\"/>")
         (at (search anchor text))
         (end (and at (search "</h2>" text :start2 at))))
    (unless end
      (error "derived-tables: specs/~A states no draft status (no w3c-doctype heading)" file))
    ;; the draft separates the date's parts by no-break spaces; the
    ;; header is plain text
    (let ((s (string-trim " " (substitute #\Space (code-char 160)
                                          (subseq text (+ at (length anchor)) end)))))
      (if (and (> (length s) 4) (string= "W3C " s :end2 4)) (subseq s 4) s))))

(defun header-line (table line)
  "LINE of TABLE's :HEADER as written: `{draft}' is the status of the
   draft TABLE's first spec is (SPEC-DRAFT-STATUS). Until internal record of 2026-10-29 S0
   (2026-10-29) the F&O 4.0 options table typed its draft's date, and named
   the draft of 15 September after it was regenerated from the draft of
   13 October."
  (let ((at (search "{draft}" line)))
    (if at
        (concatenate 'string (subseq line 0 at)
                     (spec-draft-status (spec-entry-file (first (getf table :specs))))
                     (subseq line (+ at (length "{draft}"))))
        line)))

(defun render (table stream)
  "Write TABLE's artefact to STREAM exactly as its generator writes it.
   Signals rather than returning a partial file if the engine is absent —
   a half-rendered artefact compared against a tracked one produces a
   `first difference' that describes the harness, not the source."
  (let ((parse (sym "SCAFFOLD-PARSE" "CL-XML-VOCABULARIES/DOM"))
        (transform (sym "TRANSFORM-TO-STRING" "CL-XML-VOCABULARIES/XSLT")))
    (unless (and parse transform)
      (error "derived-tables: the XSLT engine is not loaded; cannot render ~A"
             (table-path table)))
    (flet ((doc (rel) (funcall parse (repo-file rel))))
      (dolist (line (getf table :header)) (write-line (header-line table line) stream))
      (let ((semantic-xsl (doc (getf table :semantic-xsl)))
            (row-xsl (doc (getf table :row-xsl)))
            (overrides (make-hash-table :test #'equal)))
        (loop for entry in (getf table :specs)
              for key = (spec-entry-key entry)
              for file = (spec-entry-file entry)
              for producer = (spec-entry-semantic-xsl entry)
              ;; SEMANTIC is a string in every branch, and the ROW
              ;; stylesheet consumes it unchanged — that is the contract
              ;; the producers share and the reason there is only one
              ;; artefact definition.
              for semantic
                = (cond
                    ;; A producer written in Lisp, for a source XSLT
                    ;; cannot read at all. See MARKDOWN-SECTION-SKELETON.
                    ((keywordp producer)
                     (ecase producer
                       (:markdown-headings
                        (markdown-section-skeleton (repo-file file)))))
                    ;; The table's stylesheet is parsed once; an override
                    ;; is parsed once PER DISTINCT PATH and cached, so a
                    ;; second document of the same shape costs no parse.
                    (producer
                     (funcall transform
                              (or (gethash producer overrides)
                                  (setf (gethash producer overrides)
                                        (doc producer)))
                              (doc (source-file file))))
                    (t (funcall transform semantic-xsl (doc (source-file file)))))
              do (write-string
                  (funcall transform row-xsl (funcall parse semantic)
                           :parameters (list (cons "spec-key" key)))
                  stream)))
      (dolist (line (getf table :footer)) (write-line line stream)))))

(defun render-to-string (path)
  "PATH's artefact as a string. Nothing is written."
  (let ((table (or (find-table path)
                   (error "derived-tables: no table for ~A" path))))
    (with-output-to-string (s) (render table s))))

(defun emit (&optional path)
  "WRITE PATH's artefact (or every table's, with no argument). The only
   function here that touches the tree."
  (dolist (table (if path (list (or (find-table path)
                                    (error "derived-tables: no table for ~A" path)))
                     *tables*))
    (let ((out (repo-file (table-path table))))
      ;; Render fully BEFORE opening the output: a transform that fails
      ;; halfway must leave the tracked file untouched, not truncated.
      (let ((text (with-output-to-string (s) (render table s))))
        (with-open-file (s out :direction :output :if-exists :supersede
                               :if-does-not-exist :create :external-format :utf-8)
          (write-string text s)))
      (format t "~&wrote ~A~%" (table-path table)))))

;;;; cl-xml-vocabularies-tools.asd — the DEVELOPMENT TOOLING tier: the test
;;;; systems, the gate's instruments, the code and citation tools, the graph
;;;; substrate and its oracle harness. Nothing a user of the engine loads
;;;; depends on a system here, and no system here needs an external project
;;;; the user surface does not already need (data/dependency-map.sexp).
;;;;
;;;; THE TIERS (proposal, branch play/afl-tiers; docs/dependency-map.md).
;;;; cl-xml-vocabularies.asd is the user surface; this file and
;;;; cl-xml-vocabularies-contrib.asd hold the rest, every system NAME here
;;;; unchanged (the contrib's are cl-xml-vocabularies-contrib/X since
;;;; internal record of 2026-12-03, found through their own file, and this paragraph is this
;;;; file's alone).
;;;; ASDF finds cl-xml-vocabularies/X by loading cl-xml-vocabularies.asd, which
;;;; reads this file the first time a name not yet registered is asked for (its
;;;; search function, internal record of 2026-12-02: a dist's index, which reads each .asd alone,
;;;; then sees none of these systems); each system here names that file as its
;;;; :SOURCE-FILE, so
;;;; ASDF treats it as defined there. Measured 2026-10-22: without :SOURCE-FILE
;;;; ASDF warns BAD-SYSTEM-NAME on every definition and, finding the name's
;;;; .asd different from the recorded one, RE-READS both files on every lookup
;;;; — the code was loaded 5 times in a scratch test instead of once.
;;;; Tools that read the .asd as TEXT read all three (tools/reltable.lisp
;;;; *ASD-FILES*).

;;; Standalone tests for the XSD module. Loads in seconds, runs in
;;; milliseconds. Depends ONLY on cl-xml-vocabularies/xsd — proof
;;; the module is developable in isolation from XPath / XSLT.
(asdf:defsystem #:cl-xml-vocabularies/xsd-test
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Standalone tests for the XSD type registry and built-ins."
  ;; corpora: CORPUS-ROOT, where the W3C xsdtests schemas idC017a and
  ;; idC019 are read (TEST-W3C-SRC-RESOLVE-CLAUSE-4-1; internal record of 2026-11-15)
  :depends-on (#:cl-xml-vocabularies/xsd #:cl-xml-vocabularies/corpora)
  :components ((:module "test/xsd"
                :serial t
                :components
                ((:file "package")
                 (:file "builtins-tests")
                 (:file "walker-tests")
                 (:file "complex-tests")
                 (:file "refs-tests")
                 (:file "define-vocabulary-tests")
                 (:file "facet-tests")
                 (:file "mop-tests")
                 (:file "install-tests")
                 (:file "mvp4-tests")
                 (:file "sax-strictness-tests")
                 (:file "receiver-error-tests")
                 (:file "defclass-emit-tests")
                 (:file "lexical-classifier-tests")
                 (:file "octet-settle-tests")
                 (:file "schema-compiled-tests")
                 (:file "instance-complaint-tests")
                 (:file "s-xml-emit-tests")
                 (:file "runner")))))

;;; ── Swift Code DOM — Swift source as a code DOM, read through
;;;    apple/swift-syntax by the Swift package's swift-syntax-xml tool (the
;;;    image has no Swift parser): XPath over it and a lossless editor, the
;;;    REFERENCE the Swift SwiftSyntaxEditor is ported from. A consumer
;;;    above the engine, like code-dom. Narrative swift-syntax-dom-2026-10.
(asdf:defsystem #:cl-xml-vocabularies/swift-dom
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :description "Swift Code DOM — swift-syntax's lossless tree as XML, XPath over it, and a lossless structural editor (NodeIDs, splices, re-read check, undo, change feed)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies/dom     ; nav: parse-xml, the scaffold
               #:cl-xml-vocabularies/xpath)  ; xeval: swift-query
  :components ((:module "src/swift-dom"
                ;; :SERIAL, as src/eval (2026-10-20): the system's :serial
                ;; orders its one module, not these files. Measured,
                ;; reader's SELT and SWIFT-SNAPSHOT structures reach
                ;; spans, editor and anchor;
                ;; spans' SPLICE structure reaches editor.
                :serial t
                :components
                ((:file "package")
                 (:file "reader")
                 (:file "spans")
                 (:file "editor")
                 ;; after editor: shares its refusal readers
                 (:file "anchor")))))

;;; Test suite — cross-validates against Plexippus XPath.

(asdf:defsystem #:cl-xml-vocabularies/literate
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Literate XHTML as the source of a .lisp file: WEAVE,
   TANGLE (tools/literate/tangle.xsl, run by this engine), PARITY and
   ABSORB — the last carrying an edit made to a managed .lisp by the
   structure editors into its .xhtml — and VALIDATE-SOURCE, the format's
   two schemas (tools/literate/literate.rnc and .sch), which weave and absorb
   run before they write. docs/design-structured-documentation.md."
  :depends-on (#:cl-xml-vocabularies/xslt #:cl-xml-vocabularies/relaxng #:cl-xml-vocabularies/schematron
               ;; identities are revision-URI pointers, from its lexical scanner
               #:cl-xml-vocabularies/rev-uri)
  :components ((:module "tools"
                :components ((:file "literate")))))

(asdf:defsystem #:cl-xml-vocabularies/rev-uri
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Revision URIs — rev:<repo>@<commit>/<path>#<xpointer>: a file at a
   commit, and a Lisp definition in it by namespace (function(), variable(),
   method(), type(), package(), form()) or lines(). Lexical: never READs.
   Loading it registers the rev: scheme for fn:doc / fn:unparsed-text.
   docs/design-revision-uris.md."
  :depends-on (#:cl-xml-vocabularies/xpointer #:cl-xml-vocabularies/xpath-fn
               #:cl-xml-vocabularies/source-parse
               ;; the history memo's content hashes
               #:sb-md5)
  ;; typed ids (encode-pointer): their grammar and their rules, for
  ;; documents that carry a definition's identity as an xml:id
  :components ((:module "tools" :components ((:file "rev-uri")
                                             (:static-file "typed-id/typed-id.rnc")
                                             (:static-file "typed-id/typed-id.sch")))))

(asdf:defsystem #:cl-xml-vocabularies/changeset
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Definition-level changesets between sessions: the definitions
   that changed between two commits as an XLink linkbase of commit-pinned
   revision URIs (every worktree shares one object store, so they resolve in
   any session), and a three-way, per-definition merge plan against a
   worktree, applied by typed identity. narrative changesets-2026-10."
  :depends-on (#:cl-xml-vocabularies/rev-uri #:cl-xml-vocabularies/iri)
  :components ((:module "tools" :components ((:file "changeset")))))

(asdf:defsystem #:cl-xml-vocabularies/reltable
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Every source file's related links — the systems that name it,
   the defpackage of the package it is read in — as an XLink 1.1 linkbase laid
   out as a DITA relationship table (data/reltable.xml), built lexically from
   the .asd and the sources it names: from the git index by the pre-commit
   hook, from the working tree by the gate. docs/design-reltable.md."
  :depends-on (#:cl-xml-vocabularies/rev-uri #:cl-xml-vocabularies/iri)
  :components ((:module "tools"
                :components ((:file "reltable")
                             (:static-file "reltable/reltable.rnc")
                             (:static-file "reltable-to-dita.xsl")))))

(asdf:defsystem #:cl-xml-vocabularies/reltable-complete
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "The COMPLETE reltable, on demand: data/reltable.xml (what the
   .asd and the sources declare) with the DERIVED rows — each definition's
   spec citations — added by an XSLT transform that reaches the citation
   documents and section anchors through doc() (citations:<rev-uri>,
   spec-sections:). Computed when asked, stored nowhere.
   docs/design-reltable.md."
  :depends-on (#:cl-xml-vocabularies/citation-document #:cl-xml-vocabularies/rev-uri
               #:cl-xml-vocabularies/impl   ; the XSLT processor that runs the transform
               ;; #R: the two definitions it calls by name (skeleton, transform)
               #:cl-xml-vocabularies/reference)
  :components ((:module "tools"
                :components ((:file "reltable-complete")
                             (:static-file "reltable-complete.xsl")))))

(asdf:defsystem #:cl-xml-vocabularies/citation-document
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "One source file's spec citations as an XML document, each
   inside the definition that holds it — by containment in the
   non-interning parse, the definition named by its revision-URI pointer.
   The citations are spec-cohesion's edges; this adds where they sit.
   Checked by tools/citation/citations.rnc (shape) and citations.sch
   (graphability), the latter held as a ratchet (tools/citation/ledger.sexp)."
  :depends-on (#:cl-xml-vocabularies/spec-cohesion #:cl-xml-vocabularies/source-parse
               ;; form-pointers: a site's identity is a rev: URI's
               #:cl-xml-vocabularies/rev-uri)
  :components ((:module "tools"
                :components ((:file "citation-document")
                             (:static-file "citation/citations.rnc")
                             (:static-file "citation/citations.sch")
                             (:static-file "citation/ledger.sexp")))))

(asdf:defsystem #:cl-xml-vocabularies/literate-server
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "The code as literate views on localhost (internal record of 2026-11-30, decision
   1151): a file as literate XHTML, the system map as a DITA map, a form's
   page — each an XSLT stylesheet (tools/literate-server/) over one
   projection of a source file — and the spec citations as an XLink
   linkbase, code to spec anchor and back, with its coverage. The specs as
   a digest-pinned cache (data/spec-cache.sexp); a feedback note on every
   page (data/literate-feedback.xml). Serves 127.0.0.1 over the /web
   system's Clack."
  :depends-on (#:cl-xml-vocabularies-contrib/web #:cl-xml-vocabularies/citation-document
               #:cl-xml-vocabularies/xlink
               ;; the projection's identities and segments: the literate weave's scan
               #:cl-xml-vocabularies/literate
               #:quri #:bordeaux-threads #:cl-ppcre
               ;; the cache's digests and modes in Lisp (internal record of 2026-12-15)
               #:cl-xml-vocabularies/harness-os)
  :components ((:module "tools"
                :components ((:file "literate-server")
                             (:static-file "literate-server/common.xsl")
                             (:static-file "literate-server/file.xsl")
                             (:static-file "literate-server/form.xsl")
                             (:static-file "literate-server/spec.xsl")
                             (:static-file "literate-server/coverage.xsl")
                             (:static-file "literate-server/map.xsl")
                             (:static-file "literate-server/map-html.xsl")
                             (:static-file "literate-server/sections.xsl")))))

(asdf:defsystem #:cl-xml-vocabularies/citation-graph
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "The spec-citation graph built on demand from the citation
   documents: each document read back into edges (XPath), written as Turtle
   by spec-cohesion's emitter, held in this engine's RDF store and queried
   with its SPARQL. A pure function of the source — nothing stored."
  :depends-on (#:cl-xml-vocabularies/citation-document #:cl-xml-vocabularies/sparql
               #:cl-xml-vocabularies/xpath
               ;; a site's pointer canonicalised (rev-uri:canonical-pointer), so
               ;; it mints the IRI the reltable mints
               #:cl-xml-vocabularies/rev-uri
               ;; #R: the definitions it calls in files no system loads
               #:cl-xml-vocabularies/reference)
  :components ((:module "tools" :components ((:file "citation-graph")))))

(asdf:defsystem #:cl-xml-vocabularies/citation-hook
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "What an edit did to a file's spec citations, told at the
   edit: ai-interact-mcp's post-edit protocol calls CITATION-HOOK:REPORT,
   which checks the file's citation document before and after against
   tools/citation/citations.rnc and .sch and names each failure the edit
   introduced or repaired. Registers itself when loaded into that server.
   Informs; never refuses."
  :depends-on (#:cl-xml-vocabularies/citation-document
               #:cl-xml-vocabularies/relaxng #:cl-xml-vocabularies/schematron)
  ;; citation-commit-check: the same rules at the commit (tools/githooks/)
  :components ((:module "tools" :serial t
                :components ((:file "citation-hook") (:file "citation-commit-check")))))

(asdf:defsystem #:cl-xml-vocabularies/form-address
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Addresses for top-level Lisp forms, for ai-interact-mcp's
   structure editors: a revision-URI pointer or an XPath over the code
   projection (*FORM-ADDRESS-RESOLVER*), and form-type + form-name read
   through the lossless code DOM (*FORM-NAME-RESOLVER*, falling back to
   cl-mcp's matcher on NIL). Registers itself when loaded into that
   server. tools/form-address.lisp; test/form-address-tests.lisp."
  :depends-on (#:cl-xml-vocabularies/code-dom #:cl-ppcre)
  :components ((:module "tools" :components ((:file "form-address")))))

(asdf:defsystem #:cl-xml-vocabularies/lossless-edit
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "The structure editors' checks over the lossless code DOM:
   an edit that changes the NESTING of existing code (a moved delimiter) is
   reported in XPath terms, and refused by ai-interact-mcp's editors unless
   the caller allows a restructure (*STRUCTURE-CHECK*). Registers itself
   when loaded into that server. tools/lossless-edit.lisp;
   test/lossless-edit-tests.lisp."
  ;; form-address: a form's name and pointer, read as the editors read them
  :depends-on (#:cl-xml-vocabularies/code-dom #:cl-xml-vocabularies/form-address)
  :components ((:module "tools" :components ((:file "lossless-edit")))))

;;; The editor protocols as ONE preload. Measured 2026-10-06: the
;;; AI_INTERACT_MCP_PRELOAD list was copied into four server configurations
;;; and had drifted — the CLI's three named citation-hook and literate, the
;;; desktop app's named citation-hook alone — so desktop sessions had no
;;; managed-file handler (edits to literate files refused) and no
;;; form-address resolver (every `address' edit refused). A configuration
;;; names this system; the set lives here, where adding a protocol is one
;;; line in one file.
(asdf:defsystem #:cl-xml-vocabularies/editor-protocols
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Every handler cl-xml-vocabularies registers with
   ai-interact-mcp's structure editors: the post-edit citation report
   (citation-hook), the managed-file handler for literate sources
   (literate), and the form-address and form-name resolvers
   (form-address), and the nesting-change check (lossless-edit). Name it in AI_INTERACT_MCP_PRELOAD."
  :depends-on (#:cl-xml-vocabularies/citation-hook
               #:cl-xml-vocabularies/literate
               #:cl-xml-vocabularies/form-address
               #:cl-xml-vocabularies/lossless-edit))

(asdf:defsystem #:cl-xml-vocabularies/test
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Test suite for XPath function implementations"
  :depends-on (#:cl-xml-vocabularies/impl
               #:xpath
               ;; The test corpus uses cxml-stp as an ORACLE — the scaffold and
               ;; piece differentials parse with STP and compare through the
               ;; navigator; the Plexippus mock does the same. That is boundary
               ;; interop, the intended use of the optional backends, and it is
               ;; the TEST system's dependency to declare. It rode on /xslt's
               ;; until 2026-08-19 evening, when /xslt stopped carrying it and
               ;; 1,529 gate cases failed with NO-APPLICABLE-METHOD on
               ;; nav:node-type of an stp:document — the backend was not loaded.
               #:cl-xml-vocabularies/dom-stp
               #:cxml-stp
               ;; CORPUS-ROOT: where the drivers' corpus roots resolve.
               #:cl-xml-vocabularies/corpora
               ;; SPEC-COPIES:COPY-PRESENT-P: a cell that reads specs/ asks
               ;; it, and skips by the copy's name when it is absent
               ;; (internal record of 2026-12-01; SPEC-COPY-SKIP in harness.lisp)
               #:cl-xml-vocabularies/spec-copies
               ;; the compilation report's cells (internal record of 2026-12-11), run by the
               ;; engine-gap suite: an optional system the gate loads for them
               #:cl-xml-vocabularies/compilation-report)
  :components ((:module "test"
                :serial t
                ;; Every file after compile-heap is compiled with each dumped
                ;; component's IR released (test/compile-heap.lisp): SBCL 2.6.9
                ;; holds all of it to a file's end, and xqueryx-tests' 2,600
                ;; forms killed the gate's 3,072 MB heap (internal record of 2026-12-07); the whole
                ;; module since internal record of 2026-12-07 (decision of 2026-12-07), engine-gaps alone
                ;; being 28,800 lines. Every FASL the move hooks is byte-identical
                ;; (internal record of 2026-12-07 s3-fasl.txt; xqueryx-tests' own FASL varies with the
                ;; image's allocation history, hooked or bare). ASDF asks
                ;; a component's own slot first (AROUND-COMPILE-HOOK,
                ;; SLOT-BOUNDP), so the two files the hook needs are compiled
                ;; bare by their explicit NIL.
                :around-compile "CL-XML-VOCABULARIES/TEST::CALL-RELEASING-DUMPED-COMPONENTS"
                :components
                ((:file "package" :around-compile nil)
                 ;; the file compiler's per-file heap (internal record of 2026-12-07): the hook
                 ;; the module names, so compiled bare
                 (:file "compile-heap" :around-compile nil)
                 (:file "harness")
                 ;; the corpus drivers' network: a per-case response table
                 ;; and a refusal by name (internal record of 2026-11-27, decision of 2026-11-27)
                 (:file "network-mock")
                 (:file "qt3-driver")
                 (:file "xslt30-driver")
                 ;; a class and a cause for every booked, skipped or
                 ;; excluded entry the gate knows (afl-tog T2, 2026-10-22)
                 (:file "cause-classes")
                 ;; the register of every non-pass outcome, with its code,
                 ;; wrong-value digest and reason (internal record of 2026-11-29, decision of 2026-11-29)
                 (:file "case-register")
                 (:file "coercion-tests")
                 ;; the retired hand-written number words, a fixture for
                 ;; test-gap-rbnf-number-words (2026-09-29)
                 (:file "number-words-hand-tables")
                 ;; internal record of 2026-12-11's compilation report cells, which the
                 ;; engine-gap suite runs
                 (:file "compilation-report-tests")
                 (:file "engine-gaps")
                 ;; The streamed executor's standing guard: pull layer vs
                 ;; tree, a door differential with zero degrades, and the
                 ;; guards falsified (narrative/streamed-execution-2026-09).
                 (:file "streamed-execution-tests")
                 (:file "xquery-tests")
                 ;; The canonical piece document and the CL x Swift x Rust
                 ;; parity matrix (afl-pm, 2026-10-22); run-xqueryx-tests
                 ;; calls its suites
                 (:file "canonical-piece-tests")
                 ;; 2,600 top-level forms: the module's hook above was this
                 ;; file's alone until internal record of 2026-12-07
                 (:file "xqueryx-tests")))))

;;; SPARQL DAWG conformance harness — runs a curated subset of the
;;; W3C SPARQL 1.0 (DAWG) test suite against the v0.1 evaluator.
;;; Test suite expected at *rdf-tests-root* (default
;;; ~/Downloads/rdf-tests/). v0.1 does not include a string-syntax
;;; SPARQL parser, so the curated entries hand-translate .rq into
;;; s-sparql; the harness compares actual vs expected via the
;;; SPARQL Results readers + multiset solution-equality.
;;; Spec ↔ code cohesion extractor — small standalone utility that
;;; walks src/ for §N.N, @grammar/<topic>, and `W3C <test-id>` stamps
;;; and surfaces the spec↔code graph implicit in the comment conventions.
;;; No depends-on: the extractor is plain CL + UIOP. See
;;; src/spec-cohesion/README.md for shape and queries.
(asdf:defsystem #:cl-xml-vocabularies/docrecord
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :description "Docstring records — the sigils a docstring already uses (backtick = definition, UPPER = parameter, § = citation, [[x]] = memory link, docs/x.md, Measured <date>), read from the form via the code DOM into one typed record; resolution against the image and the source; the read API the gate ratchet and the write API build on."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-ppcre
               #:cl-xml-vocabularies/code-dom       ; the form-level reader
               #:cl-xml-vocabularies/spec-cohesion) ; the § / .md rules, called, not copied
  :components ((:module "src/docrecord"
                :serial t
                :components
                ((:file "package")
                 (:file "grammar")
                 (:file "index")
                 ;; the write half: one literal replaced in the source
                 ;; text, escaping owned here, verified by re-reading
                 (:file "writer")
                 ;; maps: a markdown document referencing records and
                 ;; naming the slots they must carry; gaps; scaffolding
                 (:file "maps")))))

(asdf:defsystem #:cl-xml-vocabularies/iri
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "ONE place an IRI is minted for what this project names: a file
   or a definition (a relative reference path#pointer, or an IRI
   rev:<repo>@<revision>/path#pointer) and a section of a specification
   (spec:<key>#<anchor>), with ONE percent-encoding. Every RDF generator mints
   through it, so a cross-source SPARQL join is IRI equality. No
   dependencies (spec-cohesion depends on it and, since internal record of 2026-12-10, on the
   text layer's octets meet)."
  :components ((:module "src/iri" :components ((:file "iri")))))

(asdf:defsystem #:cl-xml-vocabularies/reference
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "#R\"path#pointer\" — a reference to a Lisp definition, read with
   its package qualifiers expanded to package names (rev-uri's canonical
   pointer) and checked against the working tree when it LOADS: warn, never
   fail the read. Prints as iri:definition-ref. #nR stays the standard
   radix reader. A named readtable, :references — never the global one.
   Narrative reader-reference-2026-10."
  :depends-on (#:cl-xml-vocabularies/rev-uri #:cl-xml-vocabularies/iri #:named-readtables)
  :components ((:module "tools" :components ((:file "reference")))))

(asdf:defsystem #:cl-xml-vocabularies/spec-cohesion
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :description "Spec↔code cohesion graph extractor + query + emitter"
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  ;; section and citation IRIs are minted by the one minting module
  :depends-on (#:cl-xml-vocabularies/iri
               ;; strings to UTF-8 by the engine's one meet (internal record of 2026-12-10)
               #:cl-xml-vocabularies/text)
  :components ((:module "src/spec-cohesion"
                :serial t
                :components
                ((:file "package")
                 (:file "extract")
                 (:file "query")
                 ;; GENERATED (tools/spec-sections.sh): the section table
                 ;; of every tracked document that has a spec key, read
                 ;; out of the document rather than curated. Loads BEFORE
                 ;; corpus, which consults it.
                 (:file "sections-derived")
                 ;; GENERATED (tools/error-raise-sites.sh): per error
                 ;; code, the sections that MENTION it — the rule, where
                 ;; ERR<code> is only the error-list entry. Joins to
                 ;; sections-derived on the anchor, so it loads after it.
                 (:file "error-raise-sites-derived")
                 ;; Corpus (file-prefix → spec + curated section
                 ;; titles) sits between query and emit so emit can
                 ;; use the resolver. Pure data + one resolver fn.
                 (:file "corpus")
                 (:file "emit")
                 ;; Tier-1 ontology emitter — generates specs.ttl from the
                 ;; corpus, and renders citations as Turtle for
                 ;; tools/citation-graph.lisp (the graph, built on demand)
                 ;; and the untracked views. patterns.ttl is hand-written
                 ;; (not generated from here).
                 (:file "ontology")
                 ;; Pattern-catalogue audit — runs structural checks
                 ;; on patterns.ttl + cohesion data, annotated with the
                 ;; OWL-2-RL axioms that would carry each check under
                 ;; Tier-2 entailment.
                 (:file "audit")))))

(asdf:defsystem #:cl-xml-vocabularies/sparql-dawg
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "DAWG conformance harness for cl-xml-vocabularies/sparql v0.1"
  :depends-on (#:cl-xml-vocabularies/impl #:cl-xml-vocabularies/corpora)
  :components ((:module "test/sparql-dawg"
                :serial t
                :components
                ((:file "package")
                 (:file "driver")
                 (:file "manifest")
                 (:file "curated")))))

;;; Type-closure invariant audit — INVARIANT-test harness for the
;;; XPath/XSD type system. Asserts that every operation closes over
;;; the type registry; surfaces latent threats where operations
;;; can produce out-of-system values. Complements the spec-conformance
;;; corpora (DAWG, QT3) which test results, not invariants.
(asdf:defsystem #:cl-xml-vocabularies/type-closure-test
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Invariant audit: do XPath operations close over the XSD type system?"
  :depends-on (#:cl-xml-vocabularies/impl)
  :components ((:module "test/type-closure"
                :serial t
                :components
                ((:file "package")
                 (:file "harness")))))

;;; RDF 1.1 parser conformance harness.
;;; Reads W3C rdf-tests manifests using our own Turtle parser as the
;;; manifest reader, dispatches each test to the appropriate parser,
;;; reports per-suite pass/fail/error counts. Cleanroom: knows about
;;; manifest traversal and rdftest dispatch only; reuses sparql-dawg's
;;; graph-isomorphism for eval comparison.
(asdf:defsystem #:cl-xml-vocabularies/rdf-suite
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "W3C RDF 1.1 parser conformance harness."
  :depends-on (#:cl-xml-vocabularies/sparql-dawg)
  :components ((:module "test/rdf-suite"
                :serial t
                :components
                ((:file "package")
                 (:file "driver")))))

;;; Reader tests — standalone, independent of XPath/XSLT. Loads in
;;; seconds, runs in milliseconds. Depends ONLY on the reader system,
;;; which itself depends only on vocabularies + xnum. Proof that the
;;; reader is developable in isolation from the full stack.
(asdf:defsystem #:cl-xml-vocabularies/reader-test
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Standalone tests for the typed-reader module."
  :depends-on (#:cl-xml-vocabularies/reader)
  :components ((:module "test/reader"
                :serial t
                :components
                ((:file "package")
                 (:file "harness")
                 (:file "cases")
                 (:file "runner")))))

;;; Per-migration pinning tests. Each migrated legacy caller gets a
;;; case file here that captures its pre-migration contract as
;;; explicit assertions. The cases run against BOTH the legacy
;;; implementation (to establish baseline) and the migrated wrapper
;;; (to verify preservation) — only the definition of the function
;;; under test changes, not the cases. Permanent regression guard.
;;; Depends on /reader (obviously) AND /impl (because the legacy
;;; callers live there).
(asdf:defsystem #:cl-xml-vocabularies/reader-migration-test
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Pinning tests for each legacy caller migrated to read-typed."
  :depends-on (#:cl-xml-vocabularies/impl)
  :components ((:module "test/reader-migration"
                :serial t
                :components
                ((:file "package")
                 (:file "harness")
                 (:file "migration-parse-xnum")
                 (:file "migration-parse-xpath-double")
                 (:file "migration-tier2-callers")
                 (:file "runner")))))

;;; XSD-into-XPath migration tests — pinning regression tests for
;;; each migration step that wires the XSD facet machinery
;;; (validate-against-type, the metaclass slot-write checks, the
;;; per-builtin compiled validators) into the XPath evaluator's
;;; cast-as / constructor / castable-as / instance-of / treat-as
;;; pathways. See the harness comment for the per-step discipline:
;;; one case list documents pre- and post-migration contracts via
;;; :legacy-values / :values; :strict mode goes green as each
;;; migration step ships.
;;;
;;; Depends on /impl (where the migration target lives) AND /xsd
;;; (where the validators come from) — same shape as
;;; /reader-migration-test depending on /impl + /reader.
(asdf:defsystem #:cl-xml-vocabularies/xsd-migration-test
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Pinning tests for each XPath caller migrated to the XSD facet machinery."
  :depends-on (#:cl-xml-vocabularies/impl
               #:cl-xml-vocabularies/xsd)
  :components ((:module "test/xsd-migration"
                :serial t
                :components
                ((:file "package")
                 (:file "harness")
                 (:file "migration-narrow-integer-constructors")
                 (:file "migration-string-subtype-constructors")
                 (:file "migration-cast-result-validation")
                 (:file "migration-fn-string-arg-validation")
                 (:file "migration-fn-string-arg-bite-2")
                 (:file "migration-fn-string-arg-bite-3")
                 (:file "migration-fn-string-arg-bite-4")
                 (:file "migration-fn-string-arg-bite-5")
                 (:file "migration-fn-string-arg-bite-6")
                 (:file "migration-fn-date-arg")
                 (:file "migration-fn-time-arg")
                 (:file "migration-fn-datetime-arg")
                 (:file "migration-fn-duration-arg")
                 (:file "migration-fn-adjust-timezone")
                 (:file "migration-fn-string-arg-bite-13")
                 (:file "runner")))))

;;; Code-mapping tools — the "structured facts → RDF → SPARQL" code
;;; introspection layer, made a first-class loadable unit instead of
;;; loose (load "tools/…") files. SBCL-specific and dev-only (they
;;; require sb-introspect / the CLOS MOP), so kept OUT of the shipping
;;; library — load on demand or arm into the dev image:
;;;   (ql:quickload :cl-xml-vocabularies/code-tools)
;;;   (cg:build) (cg:impact "FN")   ; call graph
;;;   (tg:build) (tgraph:subtypes …); type/dispatch graph (nick tgraph)
;;;   (sm:map-tree …)               ; source package/def graph (cold)
;;; source-map works on un-loadable source; code/type-graph need the
;;; analysed system compiled+loaded first (who-calls / MOP see the image).
(asdf:defsystem #:cl-xml-vocabularies/code-tools
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :description "RDF/SPARQL code-mapping tools over the live image: call graph (cg), type/dispatch graph (tgraph), source-text package/def graph (sm)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on (#:cl-xml-vocabularies/impl   ; provides the rdf + sparql packages
               #:cl-xml-vocabularies/graph  ; pgraph substrate + native query core (ADR-0001)
               (:require "sb-introspect"))  ; who-calls/MOP read at compile time
  :pathname "tools"
  :serial t
  :components ((:file "code-graph")
               (:file "type-graph")
               (:file "source-map")
               ;; issue-collector (ic) relocated to its own zero-dep system
               ;; cl-xml-vocabularies/issues (pulled in via impl→xsd) when it
               ;; gained an engine consumer (XSD validation) — see the ledger.
               (:file "file-graph")          ; file-level projection of cg (fg)
               (:file "abstraction-ledger")  ; abstraction status history (aledger)
               (:file "error-audit")))       ; error-code throw-site smell audit (erra)

;;; Differential-test bridge: project cg's RDF call graph into the pgraph
;;; substrate and check the native query core against a Neo4j Cypher
;;; oracle AND cg itself (three-way agreement on the codebase's own
;;; graph). Impure/optional (pulls in the oracle harness). See
;;; tools/code-pgraph.lisp: (cgd:verify).
(asdf:defsystem #:cl-xml-vocabularies/code-tools/differential
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :description "Bridge cg's call graph into the pgraph and differential-test native queries vs a Neo4j oracle and vs cg."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :depends-on (#:cl-xml-vocabularies/code-tools
               #:cl-xml-vocabularies/graph
               #:cl-xml-vocabularies/graph/oracle)
  :pathname "tools"
  :serial t
  :components ((:file "code-pgraph")))

;;; Layered data & procedures — Software Design for Flexibility, ch.6.
;;; A base value carries named annotation layers (units, provenance,
;;; dependencies, …) that propagate through "layered procedures": the
;;; base layer runs an ordinary base procedure, each annotation layer
;;; runs its own handler, and the results bundle back into a layered
;;; datum (collapsing to a bare value when unadorned). The base
;;; procedure is arbitrary — pass the typed-math operators to layer
;;; over type-promoting arithmetic. Standalone-loadable (closer-mop
;;; only) so it can be developed and tested without the XPath engine.
(asdf:defsystem #:cl-xml-vocabularies/layered
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :description "Layered data and layered procedures (SDF ch.6): annotation layers that propagate through dispatch over an arbitrary base procedure."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:closer-mop)               ; portable MOP — funcallable procedures
  :components ((:module "src/layered"
                :serial t
                :components ((:file "package")
                             (:file "layered")))))

;;; Property-graph base model over the layered substrate (ADR-0001).
;;; The canonical fact model is a property graph — a node/edge is an
;;; identity plus property *layers* (built on cl-xml-vocabularies/layered,
;;; so a graph property and a units/provenance annotation are the same
;;; kind of thing). RDF / LPG / Cypher are pluggable PROJECTIONS over
;;; this base (generic fn PROJECT, one method per backend), not the
;;; substrate. Standalone-loadable (layered only). See
;;; docs/adr-0001-graph-substrate-layering.md.
(asdf:defsystem #:cl-xml-vocabularies/graph
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :description "Property-graph base model over the layered-datum substrate, with pluggable LPG/Cypher/RDF projections (ADR-0001)."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies/layered)
  :components ((:module "src/graph"
                :serial t
                :components ((:file "package")
                             (:file "model")
                             (:file "project")
                             (:file "query")
                             (:file "facts")
                             (:file "html")))))

;;; Docker-free unit tests for the graph substrate: algebra semantics,
;;; Cypher rendering, property layers, fact-log round trip. Complements
;;; (does not replace) the Neo4j differential harness below; wired into
;;; tools/verify-everything.lisp so the gate always exercises the graph.
(asdf:defsystem #:cl-xml-vocabularies/graph-test
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "Unit tests for the property-graph substrate (query algebra, projections, fact log)."
  :depends-on (#:cl-xml-vocabularies/graph)
  :components ((:module "test/graph"
                :serial t
                :components ((:file "graph-test")))))

;;; Neo4j-as-oracle: differential-tests the native query core (query.lisp)
;;; against a conforming Cypher engine via `docker exec cypher-shell`.
;;; Impure (shells out); kept out of the base /graph system so production
;;; never depends on the fragile engine. Load only when running the
;;; differential harness. See src/graph/oracle.lisp.
(asdf:defsystem #:cl-xml-vocabularies/graph/oracle
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :description "Differential-test harness: native pgraph queries vs a Neo4j Cypher oracle."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :serial t
  :depends-on (#:cl-xml-vocabularies/graph #:uiop)
  :components ((:module "src/graph"
                :serial t
                :components ((:file "oracle")))))

;;; What the gate's harness asks of its operating system, answered in Lisp
;;; (internal record of 2026-12-15): deleting and copying trees, links, modes, a temporary
;;; directory, the environment, SHA-256, a unified diff, a child's exit —
;;; so the suites start no rm, cp, ln, chmod, env, mktemp, shasum or patch,
;;; and read and run on SBCL for Windows. Needs only UIOP and sb-posix.
(asdf:defsystem #:cl-xml-vocabularies/harness-os
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :description "The harness's operating-system needs in Lisp: rm -rf, cp -R -p, ln -s, chmod, test -w, mktemp -d, env, command -v, shasum -a 256, patch, ls -A, and a portable child wait."
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :version "0.3.0"
  :depends-on (#:uiop (:require "sb-posix"))
  :components ((:module "tools"
                :components ((:file "harness-os")))))

;;; THE NETWORK STACK'S TESTS (internal record of 2026-12-17). Each takes its vectors from the
;;; RFCs' own text in src/net/quic/specs/, read by this engine's XPath, HTML
;;; parser, XPointer, XLink and XSLT, so the specification is the oracle; and
;;; Wycheproof's vectors from specs/wycheproof/. Interoperation with programs
;;; (Network.framework and URLSession through swiftc on a Mac; curl, OpenSSL,
;;; nghttp2's tools and caddy where found) is a counted, named skip where the
;;; program is absent, and the cells that reach Apple's own servers run only
;;; with CXV_NET_LIVE set, so no gate run touches the network. The gate's
;;; suites: net-quic, net-http, net-http2, net-http3.
(asdf:defsystem #:cl-xml-vocabularies/net-quic-test
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "QUIC, TLS 1.3, X.509 and PKI against the RFCs' own examples and Wycheproof's vectors; every RFC section the source cites exists."
  :pathname "src/net/quic"
  :depends-on (#:cl-xml-vocabularies/net-quic #:cl-xml-vocabularies/net-quic-endpoint
               #:cl-xml-vocabularies/xpath #:cl-xml-vocabularies/dom-html5
               #:cl-xml-vocabularies/xpointer #:cl-xml-vocabularies/xlink #:cl-xml-vocabularies/xslt
               #:cl-xml-vocabularies/harness-os
               #:cl-ppcre
               ;; Q7 writes PEM for OpenSSL to judge certificates by
               #:cl-base64)
  :components ((:module "test"
                :serial t
                :components
                ((:file "specs")
                 (:file "semantic")
                 (:file "q1")
                 ;; Wycheproof's vectors (specs/wycheproof/)
                 (:file "wycheproof")
                 ;; Q2: frames and packets
                 (:file "q2")
                 ;; Q3: TLS 1.3 against RFC 8448
                 (:file "q3")
                 ;; Q3: against the Mac's own QUIC
                 (:file "interop")
                 ;; Q4: streams, recovery, flow control, datagrams
                 (:file "q4")
                 ;; Q4: loss recovery against RFC 9002
                 (:file "recovery")
                 ;; Q4: flow control
                 (:file "flow")
                 ;; Q4: DATAGRAM frames
                 (:file "datagrams")
                 ;; Q5: a lossy relay, and recovery, congestion control and
                 ;; key updates seen through it
                 (:file "relay")
                 (:file "q5")
                 ;; Q6: Version Negotiation, the amplification limit,
                 ;; closing and draining, MAX_STREAMS
                 (:file "q6")
                 ;; Q7: RSA, certificates and their paths, a server's name
                 (:file "q7")
                 ;; Q8: the client against the server, ALPN, an
                 ;; application's streams, resets and closes
                 (:file "q8")))))

(asdf:defsystem #:cl-xml-vocabularies/net-http-test
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "M1, M2: HTTP's semantics layer against RFC 9110's own text, priorities and Structured Fields, read from src/net/quic/specs/."
  :pathname "src/net/http"
  :depends-on (#:cl-xml-vocabularies/net-http #:cl-xml-vocabularies/net-quic-test)
  :components ((:module "test"
                :serial t
                :components
                ((:file "package")
                 ;; M1: messages
                 (:file "m1")
                 ;; M2: priorities and Structured Fields
                 (:file "m2")))))

(asdf:defsystem #:cl-xml-vocabularies/net-http2-test
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "H1-H8: HPACK, frames, the connection, TLS 1.3 over TCP, the client and APNs, interoperation, priorities, and one stream's states as a statechart censused against the server and client — against RFC 7541's, 9113's, 8446's and 9218's own text."
  :pathname "src/net/http2"
  ;; the engine's SCXML for H8, which runs data/http2-stream-states.scxml (internal record of 2026-12-19)
  :depends-on (#:cl-xml-vocabularies/net-http2 #:cl-xml-vocabularies/net-http2-server
               #:cl-xml-vocabularies/net-quic-test #:cl-xml-vocabularies-scxml)
  :components ((:module "test"
                :serial t
                :components
                ((:file "package")
                 ;; H1: HPACK
                 (:file "h1")
                 ;; H2: frames
                 (:file "h2")
                 ;; H3: the connection, driven and against curl
                 (:file "h3")
                 ;; H4: TLS 1.3 over TCP, against RFC 8448 and three clients
                 (:file "h4")
                 ;; H5: the client's side, and APNs
                 (:file "h5")
                 ;; H6: against nghttp2's tools, curl and caddy
                 (:file "h6")
                 ;; H7: RFC 9218's priorities
                 (:file "h7")
                 ;; H8: RFC 9113 §5.1's stream states, a statechart, and the census held to it
                 (:file "h8")))))

(asdf:defsystem #:cl-xml-vocabularies/net-http3-test
  :source-file #.(merge-pathnames "cl-xml-vocabularies.asd" *load-truename*)
  :author "David Hart <david@afluentlife.com>"
  :license "MIT"
  :description "T1: QPACK against RFC 9204's own tables and examples; T2: HTTP/3 against RFC 9114's registries, then its server and client on loopback; T3: the server against curl, the client against caddy; and the old names, each an alias of its new one; the outside judges, h2spec and h3spec, against the HTTP/2 and HTTP/3 servers (internal record of 2026-12-19)."
  :pathname "src/net/http3"
  ;; net-http2-test for H6's tools (the programs found, a scratch
  ;; certificate, caddy run in a directory of its own) and its echo handler
  :depends-on (#:cl-xml-vocabularies/net-http3 #:cl-xml-vocabularies/net-quic-test
               #:cl-xml-vocabularies/net-http2-test)
  :components ((:module "test"
                :serial t
                :components
                ((:file "package")
                 ;; T1: QPACK
                 (:file "t1")
                 ;; T2: HTTP/3, its registries, then a server and a client
                 (:file "t2")
                 ;; T3: interoperation, with curl and caddy
                 (:file "t3")
                 ;; the old names, as aliases of the new
                 (:file "names")
                 ;; the outside judges, h2spec and h3spec (internal record of 2026-12-19), and
                 ;; what they are expected to find
                 (:static-file "judges-expected.sexp")
                 (:file "judges")))))

;;;; ontology.lisp — emit specs.ttl + cohesion.ttl from the index.
;;;;
;;;; The TBox + ABox for patterns lives hand-written in
;;;; docs/ontology/patterns.ttl. The spec corpus + the citation
;;;; edges are mechanical — generated here from the same data
;;;; structures the markdown emitter uses.
;;;;
;;;; Two files emitted:
;;;;
;;;;   docs/ontology/specs.ttl
;;;;     — TBox: :Spec / :SpecSection classes
;;;;     — ABox: instances populated from *spec-meta* and
;;;;       *section-titles* in corpus.lisp
;;;;
;;;;   docs/ontology/cohesion.ttl
;;;;     — ABox: every (file:line → spec-id) edge from the cohesion
;;;;       extractor, as a :CitationEdge triple
;;;;
;;;; Both are regenerable: re-run (emit-ontology-ttl) after source
;;;; changes. Mark them as generated in the file header so editors
;;;; don't hand-edit by mistake.

(in-package #:cl-xml-vocabularies/spec-cohesion)

(defparameter +ontology-base+
  "https://afluentlife.com/cl-xml-vocabularies/ontology/"
  "Base IRI for the codebase ontology. Matches what patterns.ttl
   uses for the `:` prefix.")

(defparameter *link-vocabulary*
  '(;; the specifications and their sections — specs.ttl's ABox
    (":Spec" :class "Specification" nil nil
     "src/spec-cohesion/ontology.lisp EMIT-SPEC-INSTANCES" nil
     "A specification the codebase cites, one per key of spec-cohesion's *SPEC-META*: a W3C, QT4 Community Group, IETF, OASIS or WHATWG document, or a project document a citation names by section.")
    (":SpecSection" :class "Spec Section" nil nil
     "src/spec-cohesion/ontology.lisp EMIT-SECTION-INSTANCES" nil
     "A numbered section within a specification: derived from its tracked copy (tools/spec-sections.sh), else curated in *SECTION-TITLES* for one with no tracked copy.")
    (":belongsToSpec" :property nil ":SpecSection" ":Spec"
     "src/spec-cohesion/ontology.lisp EMIT-SECTION-INSTANCES" nil
     "The specification a section is a section of.")
    (":sectionNumber" :property nil ":SpecSection" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-SECTION-INSTANCES" nil
     "The section ID as cited in code (e.g. '§17.3').")
    (":shortName" :property nil ":Spec" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-SPEC-INSTANCES" nil
     "The specification's short name as a citation writes it before a section number ('XSLT 3.0', 'F&O 3.1'): *SPEC-META*'s :short. Written since specs.ttl was first emitted; defined 2026-12-02 (internal record of 2026-12-02).")
    (":emittedBy" :property nil nil "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-LINK-VOCABULARY" nil
     "The emitter that writes a term — a file and, where one function writes it, that function — so a reader of the graph can find what puts the term there. Every term this ontology defines carries one (internal record of 2026-12-02).")
    ;; the citation graph — EMIT-COHESION-TTL over the line scan
    ;; (BUILD-INDEX) or over tools/citation-graph.lisp's edges
    (":Citation" :class "Citation Edge" nil nil
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "A citation from a code site to a spec section / grammar anchor / W3C test.")
    (":citesSpecSection" :property nil ":Citation" ":SpecSection"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The section a section-number citation names, where the corpus has that section (SECTION-ENTRY): the deep link.")
    (":citesSectionNumber" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "A section number a citation names in a specification whose section the corpus does not hold, as written ('§17.3'): a spec section that could not be deep-linked. Written since the citation edges were first emitted; defined 2026-12-02 (internal record of 2026-12-02).")
    (":fromFile" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The citing file, project-relative.")
    (":siteFragment" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "THE IDENTITY of the citing site within its file, as the fragment a locator uses: the qualified definition, and a second segment when this (file, definition, document, section) key carries more than one citation — the author's slug where one is written, an ordinal where none is. The same string docs/ontology/citation-linkbase.xml puts after the file in xlink:href, so the two artefacts name one thing. Added 2026-09-21 with the identity-keyed subject; the document joined the key 2026-10-30 (internal record of 2026-10-30), so one anchor cited from two versions is two sites, not an ordinal pair.")
    (":fromFunction" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The citing definition, FULLY QUALIFIED as PACKAGE::NAME so a consumer can look the symbol up without reopening the file. Until 2026-08-30 this was the bare local name: of 1532 edges, 1311 were bare and the 34 that looked qualified carried a package-local NICKNAME, which this project resolves through the FILE's in-package and never through a symbol's home package — so 1345 of 1532 could not be resolved at all from this graph. A name that already carries a prefix is left as written rather than double-qualified; :fromPackage is the reading package that resolves it.")
    (":fromPackage" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The citing file's reading package, from its in-package form. Emitted alongside the qualified name so a consumer can call find-symbol without splitting a string, and so a nickname-prefixed name has something to resolve against.")
    (":inFile" :property nil ":Citation" nil
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The citing file as its minted IRI (cl-xml-vocabularies/iri FILE-IRI), beside the :fromFile literal: the name the reltable uses, so a join with it is IRI equality. Absolute at IRI:*REVISION*. Written since 2026-10-04; defined 2026-12-02 (internal record of 2026-12-02).")
    (":inDefinition" :property nil ":Citation" nil
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The citing definition as its minted IRI (cl-xml-vocabularies/iri DEFINITION-IRI), present when the edge carries its site (an edge from a citation document): the name the reltable gives the definition. Written since 2026-10-04; defined 2026-12-02 (internal record of 2026-12-02).")
    (":declaresSpec" :property nil ":Citation" ":Spec"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "Present when the citation NAMES its document in the prose — \"XSLT 2.0 §20.2.6\", \"XPath F&O §3.5\". Emitted because a declaration and a directory guess are different kinds of claim and should be distinguishable in the graph: 468 of 1473 section citations declare, and 191 of those name a document their directory does not.")
    (":ProjectDocument" :class "Project Document" nil nil
     "src/spec-cohesion/ontology.lisp EMIT-DOCUMENT-INSTANCES" (:cohesion)
     "One of the project's own pages that a citation names by key, spec:doc-PAGE#ID (tools/doc-copies.lisp: a docs/techniques/ page, each section an id that is never renamed): a document the code cites the way it cites a specification, but not a specification, so not a :Spec. One per doc- key the citations name, labelled with the key. Added 2026-12-08 (internal record of 2026-12-08, decision of 2026-12-08): until then :declaresSpec typed four of them :Spec by its range alone.")
    (":declaresDocument" :property nil ":Citation" ":ProjectDocument"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The project document an XLink-shaped citation names by its doc- key (spec:doc-PAGE#ID) — what :declaresSpec is for a specification's key. Added 2026-12-08 (internal record of 2026-12-08, decision of 2026-12-08).")
    (":citesDocumentSection" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The section of a PROJECT document — qualified by the document, because a bare section number names nothing outside a specification. Distinct from :citesSpecSection and :citesSectionNumber, both of which assert a W3C specification. Added 2026-08-30: 29 citations naming a markdown document were emitted as spec citations, 25 of them carrying a specification taken from the directory their file happens to sit in.")
    (":inDocument" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The project document a :doc-section citation names, as written in the source.")
    (":citesDocument" :property nil ":Citation" nil
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The project document a :doc-section citation names, as its file IRI (cl-xml-vocabularies/iri) — present only when the document is in the tree; a memory-dir design note has none. The reltable's doc-section target names the same file. Added 2026-10-04.")
    (":citesDocumentAnchor" :property nil ":Citation" nil
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The cited section of a project document as an IRI: the document's file IRI and the slug of its heading numbered as cited (derived-tables' slug rule, the one reltable-complete's doc-section targets use), so a citation and the reltable meet by IRI equality. Absent when no numbered heading has that number. Added 2026-10-04.")
    (":citationKind" :property nil ":Citation" nil
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "One of :spec-section, :doc-section, :grammar-anchor, :test-id, :spec-fragment.")
    (":citesAnchor" :property nil ":Citation" nil
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The anchor an XLink-shaped citation (spec:KEY#FRAGMENT) dereferences in the tracked document — a :SpecSection IRI when the fragment is a numbered section, else the :Spec-anchor-id form docs/ontology/anchors.ttl mints, so a code site and the specification's own cross-references meet on one node. Added 2026-09-04.")
    (":linkRole" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "What the citing site asserts about the anchor — confirms, sharpens, gap, artefact (the return-leg kinds), implements, or cites. The typed arc: the same value names the arcrole urn:x-cl-xml-vocabularies:role:ROLE in the citation linkbase, each defined here.")
    (":citesRevision" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The revision of a moving (draft) document an XLink-shaped citation names after its key, KEY@REV: the draft's own date or a prefix of its retrieval SHA-256, as specs/drafts/register.xml names it. Absent: the citation is of the current revision. Its anchor and title are checked against that revision's file. Added 2026-10-31 (internal record of 2026-10-31).")
    (":linkTitle" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" (:cohesion)
     "The phrase the site quotes from the anchor's text; citation-targets checks it occurs there.")
    ;; written only for edges from a citation document (tools/citation-graph.lisp);
    ;; the line scan's Turtle carries none of these
    (":inSite" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-PLACEMENT" nil
     "The definition holding the citation, by its revision-URI pointer. Defined until 2026-12-02 in tools/citation-graph.lisp's own TBox, beside this ontology (internal record of 2026-12-02).")
    (":carrier" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-PLACEMENT" nil
     "Where in the definition the citation is written: docstring, comment, comment-above or string. One per carrier when the citing prose mentions the anchor in more than one.")
    (":placement" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-PLACEMENT" nil
     "For a citation outside every definition: header or detached.")
    (":attribution" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-PLACEMENT" nil
     "Why its spec is believed: declared, document, path or none.")
    (":scope" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-PLACEMENT" nil
     "What the citation is about: one definition, a section (a ;;; heading and the forms under it) or the file (a ;;;; comment).")
    (":mentions" :property nil ":Citation" "xsd:integer"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-PLACEMENT" nil
     "How many times the citing prose mentions this anchor — one edge, its mentions counted (citation-graph:graph-edges).")
    (":about" :property nil ":Citation" "xsd:string"
     "src/spec-cohesion/ontology.lisp EMIT-CITATION-EDGE" nil
     "For a section citation: each definition under the heading, by its revision-URI pointer.")
    ;; the citation roles: the arcroles of the citation linkbase
    ;; (EMIT-LINKBASE-XML), from a code site's locator to the anchor's;
    ;; +FRAGMENT-ROLES+ and tools/citation/citations.rnc's role choice
    ;; enumerate the same six
    ("<urn:x-cl-xml-vocabularies:role:cites>" :property "cites" nil nil
     "src/spec-cohesion/ontology.lisp EMIT-LINKBASE-XML" nil
     "The site cites the anchor: it names the passage its code answers to, and claims no more. The role of a fragment citation that names none, and of every section citation.")
    ("<urn:x-cl-xml-vocabularies:role:implements>" :property "implements" nil nil
     "src/spec-cohesion/ontology.lisp EMIT-LINKBASE-XML" nil
     "The site implements the anchor: the definition is where the passage's rule is carried out.")
    ("<urn:x-cl-xml-vocabularies:role:confirms>" :property "confirms" nil nil
     "src/spec-cohesion/ontology.lisp EMIT-LINKBASE-XML" nil
     "A return-leg kind: the site records that the anchor's text confirms what the code does, read from the specification after the code was written.")
    ("<urn:x-cl-xml-vocabularies:role:sharpens>" :property "sharpens" nil nil
     "src/spec-cohesion/ontology.lisp EMIT-LINKBASE-XML" nil
     "A return-leg kind: the site records that the anchor's text narrows what the code had assumed.")
    ("<urn:x-cl-xml-vocabularies:role:gap>" :property "gap" nil nil
     "src/spec-cohesion/ontology.lisp EMIT-LINKBASE-XML" nil
     "A return-leg kind: the site records that the code does not yet do what the anchor requires.")
    ("<urn:x-cl-xml-vocabularies:role:artefact>" :property "artefact" nil nil
     "src/spec-cohesion/ontology.lisp EMIT-LINKBASE-XML" nil
     "A return-leg kind: the site records an artefact of the specification itself — an erratum, an inconsistency, a draft's defect — at the anchor.")
    ;; the literate server's linkbase (tools/literate-server.lisp LINKBASE,
    ;; its +ARCROLES+ and +ROLES+)
    ("<urn:cl-xml-vocabularies:literate-server:spec-citations>" :class "spec citations" nil nil
     "tools/literate-server.lisp LINKBASE" nil
     "The role of the literate server's one extended link: the code's spec citations, code to anchor and back, with the corpus cases that exercise the code.")
    ("<urn:cl-xml-vocabularies:literate-server:cites>" :property "cites" nil nil
     "tools/literate-server.lisp LINK-GRAPH" nil
     "From a citing or raising form's locator to a spec anchor's: the form cites the anchor. Every citation role but implements collapses to this one in the literate server's view.")
    ("<urn:cl-xml-vocabularies:literate-server:implements>" :property "implements" nil nil
     "tools/literate-server.lisp LINK-GRAPH" nil
     "From a form's locator to a spec anchor's: the form's citation has the role implements.")
    ("<urn:cl-xml-vocabularies:literate-server:implemented-by>" :property "implemented by" nil nil
     "tools/literate-server.lisp LINK-GRAPH" nil
     "From a spec anchor's locator back to each form that cites it: the inverse arc, so a reader at the specification reaches the code.")
    ("<urn:cl-xml-vocabularies:literate-server:exercised-by>" :property "exercised by" nil nil
     "tools/literate-server.lisp LINK-GRAPH" nil
     "From a form's locator to a corpus case's resource: a test case whose recorded outcome names the form's file. The project's `tests' relation: no emitter relates a case to a spec anchor directly.")
    ;; the reltable (tools/reltable.lisp, its +TERMS+): locator roles as
    ;; classes, arcroles as properties between them
    ("<urn:cl-xml-vocabularies:reltable:system>" :class "system" nil nil
     "tools/reltable.lisp RENDER" nil
     "An ASDF system, located by its definition's revision-URI pointer in its .asd.")
    ("<urn:cl-xml-vocabularies:reltable:source-file>" :class "source file" nil nil
     "tools/reltable.lisp RENDER" nil
     "A source file a system's :file component names, or a file read in a package.")
    ("<urn:cl-xml-vocabularies:reltable:static-file>" :class "static file" nil nil
     "tools/reltable.lisp RENDER" nil
     "A file a system's :static-file component names.")
    ("<urn:cl-xml-vocabularies:reltable:external-system>" :class "external system" nil nil
     "tools/reltable.lisp RENDER" nil
     "A system a system depends on that this repository does not define (a resource, named).")
    ("<urn:cl-xml-vocabularies:reltable:require-module>" :class "require module" nil nil
     "tools/reltable.lisp RENDER" nil
     "A module a system's (:require …) dependency names (a resource, named).")
    ("<urn:cl-xml-vocabularies:reltable:package-definition>" :class "package definition" nil nil
     "tools/reltable.lisp RENDER" nil
     "A defpackage form, by its revision-URI pointer.")
    ("<urn:cl-xml-vocabularies:reltable:specification>" :class "specification" nil nil
     "tools/reltable.lisp RENDER" nil
     "A declared capability's specification version, spec:KEY — the citations' own identity for it (data/capabilities.xml).")
    ("<urn:cl-xml-vocabularies:reltable:conformance-evidence>" :class "conformance evidence" nil nil
     "tools/reltable.lisp RENDER" nil
     "A file a capability names as its conformance evidence: a test suite's results, a census.")
    ("<urn:cl-xml-vocabularies:reltable:backlog-item>" :class "backlog item" nil nil
     "tools/reltable.lisp RENDER" nil
     "The docs/backlog/ page holding a capability's reasoning.")
    ("<urn:cl-xml-vocabularies:reltable:has-component>" :property "has component"
     "<urn:cl-xml-vocabularies:reltable:system>" "<urn:cl-xml-vocabularies:reltable:source-file>"
     "tools/reltable.lisp RENDER" nil
     "A system has a source file among its components.")
    ("<urn:cl-xml-vocabularies:reltable:has-static-file>" :property "has static file"
     "<urn:cl-xml-vocabularies:reltable:system>" "<urn:cl-xml-vocabularies:reltable:static-file>"
     "tools/reltable.lisp RENDER" nil
     "A system has a static file among its components.")
    ("<urn:cl-xml-vocabularies:reltable:depends-on>" :property "depends on"
     "<urn:cl-xml-vocabularies:reltable:system>" nil
     "tools/reltable.lisp RENDER" nil
     "A system depends on another: a system of this repository, an external system or a required module.")
    ("<urn:cl-xml-vocabularies:reltable:loads-after>" :property "loads after" nil nil
     "tools/reltable.lisp RENDER" nil
     "Within a system, a component file loads after another (:serial order or a component's :depends-on): one arc per edge of the load order, between source or static files.")
    ("<urn:cl-xml-vocabularies:reltable:read-in>" :property "read in"
     "<urn:cl-xml-vocabularies:reltable:source-file>" "<urn:cl-xml-vocabularies:reltable:package-definition>"
     "tools/reltable.lisp RENDER" nil
     "A file is read in a package: its in-package names the package the defpackage defines.")
    ("<urn:cl-xml-vocabularies:reltable:implementation-of>" :property "implementation of"
     "<urn:cl-xml-vocabularies:reltable:system>" "<urn:cl-xml-vocabularies:reltable:specification>"
     "tools/reltable.lisp RENDER" nil
     "A system implements a declared capability's specification.")
    ("<urn:cl-xml-vocabularies:reltable:evidences>" :property "evidences"
     "<urn:cl-xml-vocabularies:reltable:conformance-evidence>" "<urn:cl-xml-vocabularies:reltable:specification>"
     "tools/reltable.lisp RENDER" nil
     "A file is a capability's conformance evidence.")
    ("<urn:cl-xml-vocabularies:reltable:plans>" :property "plans"
     "<urn:cl-xml-vocabularies:reltable:backlog-item>" "<urn:cl-xml-vocabularies:reltable:specification>"
     "tools/reltable.lisp RENDER" nil
     "The backlog item plans the capability: its status is planned.")
    ("<urn:cl-xml-vocabularies:reltable:considers>" :property "considers"
     "<urn:cl-xml-vocabularies:reltable:backlog-item>" "<urn:cl-xml-vocabularies:reltable:specification>"
     "tools/reltable.lisp RENDER" nil
     "The backlog item considers the capability: its status is considered.")
    ("<urn:cl-xml-vocabularies:reltable:declines>" :property "declines"
     "<urn:cl-xml-vocabularies:reltable:backlog-item>" "<urn:cl-xml-vocabularies:reltable:specification>"
     "tools/reltable.lisp RENDER" nil
     "The backlog item declines the capability: its status is declined. Written when a capability is declined; none is at 2026-12-02.")
    ("<urn:cl-xml-vocabularies:reltable:assesses>" :property "assesses"
     "<urn:cl-xml-vocabularies:reltable:backlog-item>" "<urn:cl-xml-vocabularies:reltable:specification>"
     "tools/reltable.lisp RENDER" nil
     "The backlog item assesses the capability: any other status.")
    ;; the reltable's complete view (tools/reltable-complete.xsl): the
    ;; links derived on demand — literate blocks to definitions, citations
    ;; to sections
    ("<urn:cl-xml-vocabularies:reltable:literate-block>" :class "literate block" nil nil
     "tools/reltable-complete.xsl" nil
     "A block of a literate document (a data-for weave) that tangles to a definition.")
    ("<urn:cl-xml-vocabularies:reltable:definition>" :class "definition" nil nil
     "tools/reltable-complete.xsl" nil
     "A top-level definition, by its revision-URI pointer: a citation's site, or a literate block's tangle target.")
    ("<urn:cl-xml-vocabularies:reltable:file-section>" :class "file section" nil nil
     "tools/reltable-complete.xsl" nil
     "A ;;; section of a source file — a heading and the forms under it — as a citation's site.")
    ("<urn:cl-xml-vocabularies:reltable:doc-section>" :class "document section" nil nil
     "tools/reltable-complete.xsl" nil
     "A section of a project document a citation names (its file and the slug of the numbered heading).")
    ("<urn:cl-xml-vocabularies:reltable:spec-section>" :class "specification section" nil nil
     "tools/reltable-complete.xsl" nil
     "A section of a specification a citation names.")
    ("<urn:cl-xml-vocabularies:reltable:tangles-to>" :property "tangles to"
     "<urn:cl-xml-vocabularies:reltable:literate-block>" "<urn:cl-xml-vocabularies:reltable:definition>"
     "tools/reltable-complete.xsl" nil
     "A literate block tangles to the definition it holds the text of (docs/design-reltable.md N6).")
    ("<urn:cl-xml-vocabularies:reltable:cites>" :property "cites" nil nil
     "tools/reltable-complete.xsl" nil
     "A site (a definition, a file section or a file) cites a specification section or a project document's section, its mentions counted (docs/design-reltable.md N5); the complete table's form of the citation graph's :Citation.")
    ;; the changesets between sessions (tools/changeset.lisp RENDER):
    ;; theirs and base locators of one changed definition
    ("<urn:cl-xml-vocabularies:changeset:supersedes>" :property "supersedes" nil nil
     "tools/changeset.lisp RENDER" nil
     "Their revision of a definition supersedes the base's: the definition changed between the two commits.")
    ("<urn:cl-xml-vocabularies:changeset:adds>" :property "adds" nil nil
     "tools/changeset.lisp RENDER" nil
     "Their revision adds the definition, with no definition named to follow.")
    ("<urn:cl-xml-vocabularies:changeset:follows>" :property "follows" nil nil
     "tools/changeset.lisp RENDER" nil
     "Their revision adds the definition after the one the `after' locator names, so the receiver inserts it there.")
    ("<urn:cl-xml-vocabularies:changeset:removes>" :property "removes" nil nil
     "tools/changeset.lisp RENDER" nil
     "Their revision removes the base's definition.")
    ;; the test-outcome graph (tools/outcome-graph.lisp and its three
    ;; projections, docs/backlog/test-outcome-graph.xhtml)
    (":TestRun" :class "Test Run" nil nil
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "One gate (or complement) run's per-case outcomes, urn:cl-xml-vocabularies:test:run:COMMIT:STARTED.")
    (":TestOutcome" :class "Test Outcome" nil nil
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "One case's outcome in one run: a blank node, written untyped (its :ofCase and :inRun say what it is).")
    (":TestCase" :class "Test Case" nil nil
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "A corpus test case, urn:cl-xml-vocabularies:test:case:CORPUS:SET:NAME; written untyped.")
    (":TestSet" :class "Test Set" nil nil
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "A corpus's test set, urn:cl-xml-vocabularies:test:set:CORPUS:SET; written untyped.")
    (":TestCorpus" :class "Test Corpus" nil nil
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "A test corpus (qt3, qt4, xslt30, …), urn:cl-xml-vocabularies:test:corpus:NAME; written untyped.")
    (":FailureCause" :class "Failure Cause" nil nil
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "A booked cause of failing cases, urn:cl-xml-vocabularies:test:cause:ID; written untyped.")
    (":runKind" :property nil ":TestRun" "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "gate or complement.")
    (":commit" :property nil ":TestRun" "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The commit the run judged.")
    (":host" :property nil ":TestRun" "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The host the run ran on.")
    (":started" :property nil ":TestRun" "xsd:dateTime"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "When the run started.")
    (":ofCase" :property nil ":TestOutcome" ":TestCase"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The case an outcome is of.")
    (":inRun" :property nil ":TestOutcome" ":TestRun"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The run an outcome was recorded in.")
    (":inSuite" :property nil ":TestOutcome" "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The gate suite (a RUN-ALL label) that recorded the outcome.")
    (":outcome" :property nil ":TestOutcome" "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "pass, fail, skip or another of the results document's outcomes.")
    (":errorCode" :property nil ":TestOutcome" "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The error code the case raised, where it raised one.")
    (":reason" :property nil ":TestOutcome" "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "Why the case was skipped or failed, as the results document says.")
    (":causeClass" :property nil nil "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The class of a failure's booked cause, on the outcome and on the cause.")
    (":causedBy" :property nil ":TestOutcome" ":FailureCause"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The booked cause of a failing outcome.")
    (":causeId" :property nil ":FailureCause" "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The cause's identifier in its booking table.")
    (":caseName" :property nil ":TestCase" "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The case's name in its set.")
    (":inSet" :property nil ":TestCase" ":TestSet"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The set a case belongs to (also written for a booked case by tools/outcome-graph.lisp PROJECT-BOOKINGS).")
    (":setName" :property nil ":TestSet" "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The set's name in its corpus.")
    (":inCorpus" :property nil ":TestSet" ":TestCorpus"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The corpus a set belongs to.")
    (":corpusName" :property nil ":TestCorpus" "xsd:string"
     "tools/outcome-graph/results-to-ntriples.xsl" nil
     "The corpus's name.")
    (":testsSpecAnchor" :property "tests" ":TestSet" nil
     "tools/outcome-graph/catalogue-to-ntriples.xsl" nil
     "THE `tests' LINK KIND: a test set tests the specification anchor its catalogue's link names (spec:KEY#idref, offered to each key of the document's family and joining where the anchor exists, through owl:sameAs). Written since 2026-10-22; internal record of 2026-12-02's census missed it, counting `tests' as a citation role only.")
    (":testsSectionRef" :property nil ":TestSet" nil
     "tools/outcome-graph/catalogue-to-ntriples.xsl" nil
     "A test set tests a section its catalogue names by number: a blank node carrying :refSpec and :refNumber.")
    (":refSpec" :property nil nil ":Spec"
     "tools/outcome-graph/catalogue-to-ntriples.xsl" nil
     "The specification of a :testsSectionRef.")
    (":refNumber" :property nil nil "xsd:string"
     "tools/outcome-graph/catalogue-to-ntriples.xsl" nil
     "The section number of a :testsSectionRef, with its section sign.")
    (":inSystem" :property nil nil "xsd:string"
     "tools/outcome-graph/reltable-to-ntriples.xsl" nil
     "A source file (its revision IRI, the citation graph's :inFile) is a component of the named ASDF system, read from data/reltable.xml.")
    (":bookedIn" :property nil ":TestCase" "xsd:string"
     "tools/outcome-graph.lisp PROJECT-BOOKINGS" nil
     "The booking table (a ledger of the gate's expected failures or skips) a case is booked in.")
    ;; the layered spec link's rows as triples (tools/spec-links.lisp TURTLE)
    (":Quote" :class "Quote" nil nil
     "tools/spec-links.lisp TURTLE" nil
     "A verified quote: a passage of a specification the code quotes, held as data/spec-links.sexp's row — its durable key (the copy's digest, an XPath into the copy, the quote's hash) and its public link (internal record of 2026-12-02).")
    (":quotes" :property "quotes" nil ":Quote"
     "tools/spec-links.lisp TURTLE" nil
     "A citing file quotes the passage: the relation each spec-links row holds, from each file its :sites names.")
    (":quoteText" :property nil ":Quote" "xsd:string"
     "tools/spec-links.lisp TURTLE" nil
     "The quote as the tracked copy spells it, whitespace collapsed.")
    (":quoteHash" :property nil ":Quote" "xsd:string"
     "tools/spec-links.lisp TURTLE" nil
     "SHA-256 of the quote's UTF-8, its first 16 hex digits: the quote's identity.")
    (":quotedIn" :property nil ":Quote" "xsd:string"
     "tools/spec-links.lisp TURTLE" nil
     "The spec-queries key of the document the quote is in (KEY@DATE for a held revision of a moving draft; doc-PAGE for a project page).")
    (":copyDigest" :property nil ":Quote" "xsd:string"
     "tools/spec-links.lisp TURTLE" nil
     "SHA-256 of the tracked copy the key was made against, its first 16 hex digits.")
    (":quoteXPath" :property nil ":Quote" "xsd:string"
     "tools/spec-links.lisp TURTLE" nil
     "An XPath selecting, in the tracked copy, the smallest element holding the quote, climbing from the nearest id the page carries.")
    (":publicLink" :property nil ":Quote" nil
     "tools/spec-links.lisp TURTLE" nil
     "The link a stranger follows: the canonical page, the nearest id it carries and a URL Fragment Text Directive for the quote.")
    ;; the spec geometry's markup layer (tools/spec-geometry.lisp TRIPLES,
    ;; derived on demand from the tracked copies; internal record of 2026-12-07, decision of 2026-12-07)
    (":SpecTerm" :class "Spec Term" nil nil
     "tools/spec-geometry.lisp TRIPLES" nil
     "A term a specification defines, named by the anchor its definition carries: the node <spec:KEY#ID> (cl-xml-vocabularies/iri SPEC-IRI), typed :SpecAnchor too so anchors.ttl's :inSpec and :anchorId apply to it. Derived on demand from the tracked copy, never committed (internal record of 2026-12-07).")
    (":SpecRule" :class "Spec Rule" nil nil
     "tools/spec-geometry.lisp TRIPLES" nil
     "One normative sentence at one place in a specification's text (docs/design-spec-geometry.md §1). The markup gives one kind, an error code's defining sentence (:ErrorCode); data/spec-geometry.sexp pins the others it names by their quotes.")
    (":ErrorCode" :class "Error Code" nil nil
     "tools/spec-geometry.lisp TRIPLES" nil
     "An error code a specification defines (XTSE0010, FOER0000 ...) at its anchor, typed :SpecRule too: the sentence that defines it.")
    (":defines" :property "defines" nil nil
     "tools/spec-geometry.lisp TRIPLES" nil
     "A section (the :SpecAnchor of its div's id) holds the definition of a :SpecTerm or an :ErrorCode.")
    (":usesTerm" :property "uses term" nil ":SpecTerm"
     "tools/spec-geometry.lisp TRIPLES" nil
     "A term, rule or section refers by markup (a term reference or a link) to a term's definition, in its own document or another one.")
    (":sameNameAs" :property "same name as" ":SpecTerm" ":SpecTerm"
     "tools/spec-geometry.lisp TRIPLES" nil
     "Two documents of one generation (the seven 4.0, or the four 3.1) each define a term of this title; written both ways. :wording says whether their texts agree.")
    (":editionOf" :property "edition of" nil nil
     "tools/spec-geometry.lisp TRIPLES" nil
     "A 4.0 document's term or error code is the later edition of the one with its anchor in the 3.1 document it revises (spec-geometry's *EDITIONS*); :editionChange says whether its text moved.")
    (":wording" :property nil ":SpecTerm" "xsd:string"
     "tools/spec-geometry.lisp TRIPLES" nil
     "How a term's definition stands against the others of its title in its generation: sole, by-reference, identical or own-words. A literal on the term because an edge (:sameNameAs) cannot carry a value.")
    (":editionChange" :property nil nil "xsd:string"
     "tools/spec-geometry.lisp TRIPLES" nil
     "same or changed: whether a definition's text is the text of the edition it revises (:editionOf). A literal on the later node, because the edge cannot carry it."))
  "Every term the project's emitters write, DEFINED ONCE (internal record of 2026-12-02,
   decision of 2026-12-02; internal record of 2026-12-02 F6): (TERM KIND LABEL DOMAIN RANGE EMITTER
   VIEWS COMMENT), TERM as Turtle writes it, KIND :CLASS or :PROPERTY,
   EMITTER the file and function that write it. EMIT-SPECS-TTL renders
   every row into docs/ontology/specs.ttl, the ontology ontology-freshness
   regenerates and compares; EMIT-COHESION-TTL renders the rows whose VIEWS
   hold :COHESION into its own view, from this one table. anchors.ttl's
   terms are its stylesheet's (tools/spec-anchor-graph-ttl.xsl), not
   repeated here. tools/ontology-terms.lisp's cell fails on a term an
   emitter writes that no row (or anchors.ttl) defines.")

(defun emit-ontology-ttl (&key (root-rel "src/"))
  "Generate docs/ontology/specs.ttl (tracked: the specifications and their
   sections, which change with the section tables, not with the code), and
   cohesion.ttl + citation-linkbase.xml from the line-scanned index into
   *VIEWS-DIRECTORY* (untracked views; the graph itself is built on demand
   by tools/citation-graph.lisp). patterns.ttl is hand-written and not
   regenerated by this.

   Returns the list of pathnames written."
  (let ((edges (build-index :root-rel root-rel))
        (specs-path (merge-pathnames "docs/ontology/specs.ttl"
                                      (project-root)))
        (cohesion-path (merge-pathnames "cohesion.ttl"
                                         (merge-pathnames *views-directory* (project-root))))
        (linkbase-path (merge-pathnames "citation-linkbase.xml"
                                         (merge-pathnames *views-directory* (project-root)))))
    (ensure-directories-exist specs-path)
    (ensure-directories-exist cohesion-path)
    (with-open-file (s specs-path :direction :output
                                  :if-exists :supersede
                                  :if-does-not-exist :create
                                  :external-format :utf-8)
      (emit-specs-ttl s))
    (with-open-file (s cohesion-path :direction :output
                                     :if-exists :supersede
                                     :if-does-not-exist :create
                                     :external-format :utf-8)
      (emit-cohesion-ttl s edges))
    (with-open-file (s linkbase-path :direction :output
                                     :if-exists :supersede
                                     :if-does-not-exist :create
                                     :external-format :utf-8)
      (emit-linkbase-xml s edges))
    (list specs-path cohesion-path linkbase-path)))

;;; ===================================================================
;;; specs.ttl — TBox for Spec / SpecSection + corpus instances
;;; ===================================================================

(defun emit-specs-ttl (s)
  (emit-prologue s "specs.ttl"
                 "Auto-generated from src/spec-cohesion/corpus.lisp.")
  (emit-spec-tbox s)
  (emit-spec-instances s)
  (emit-section-instances s))

(defun emit-prologue (s file-name source-note)
  (format s "# ~A — GENERATED FILE, DO NOT HAND-EDIT.~%" file-name)
  (format s "# ~A~%" source-note)
  ;; The command RUNS AS PRINTED — fully qualified package name and the
  ;; load-system line that has to precede it. See `regen-command'.
  (format s "# Re-generate with:~%#   ~A~%~%" (regen-command "emit-ontology-ttl"))
  (format s "@prefix : <~A> .~%" +ontology-base+)
  (format s "@prefix rdf:  <http://www.w3.org/1999/02/22-rdf-syntax-ns#> .~%")
  (format s "@prefix rdfs: <http://www.w3.org/2000/01/rdf-schema#> .~%")
  (format s "@prefix xsd:  <http://www.w3.org/2001/XMLSchema#> .~%~%"))

(defun emit-spec-tbox (s)
  "specs.ttl's TBox: every term the project's emitters write, from
   *LINK-VOCABULARY* (internal record of 2026-12-02) — the ontology's one definition of each."
  (format s "###############################################################################~%")
  (format s "# TBox — every term the project's emitters write, each defined once,~%")
  (format s "# with its emitter (spec-cohesion's *LINK-VOCABULARY*)~%")
  (format s "###############################################################################~%~%")
  (emit-link-vocabulary s *link-vocabulary*))

(defun emit-link-vocabulary (s rows)
  "ROWS of *LINK-VOCABULARY* as Turtle definitions, one a term, each
   beginning its line with the term: its kind, label, domain and range
   where it has them, its emitter (:emittedBy) and its definition."
  (dolist (row rows)
    (destructuring-bind (term kind label domain range emitter views comment) row
      (declare (ignore views))
      (format s "~A a ~A ;~%" term (if (eq kind :class) "rdfs:Class" "rdf:Property"))
      (when label
        (format s "    rdfs:label \"~A\" ;~%" (escape-ttl-string label)))
      (when (or domain range)
        (format s "   ~@[ rdfs:domain ~A ;~]~@[ rdfs:range ~A ;~]~%" domain range))
      (format s "    :emittedBy \"~A\" ;~%" (escape-ttl-string emitter))
      (format s "    rdfs:comment \"~A\" .~%~%" (escape-ttl-string comment)))))

(defun emit-spec-instances (s)
  (format s "###############################################################################~%")
  (format s "# ABox — :Spec instances (one per W3C document we cite)~%")
  (format s "###############################################################################~%~%")
  (dolist (entry *spec-meta*)
    (let* ((key (car entry))
           (meta (cdr entry))
           (spec-iri (spec-key-to-iri key))
           (title (getf meta :title))
           (short (getf meta :short))
           (url (getf meta :url-base)))
      (format s "~A a :Spec ;~%" spec-iri)
      (format s "    rdfs:label \"~A\" ;~%" (escape-ttl-string title))
      (format s "    :shortName \"~A\" ;~%" (escape-ttl-string short))
      (format s "    rdfs:seeAlso <~A> .~%~%" url))))

(defun emit-section-instances (s)
  "Every section this project can name, DERIVED first and curated after.

   Until 2026-08-30 this emitted only the 53 hand-curated entries, of
   which the 29 that could be checked were right 6 times. It now emits
   1220 sections read out of the tracked documents plus the 19 curated
   ones for specs with no document — so the ontology's :SpecSection
   instances stop being a sample of what somebody thought worth writing
   down and become the actual sectioning of the specs this engine
   implements."
  (format s "###############################################################################~%")
  (format s "# ABox — :SpecSection instances~%")
  (format s "#   DERIVED from the tracked documents (tools/spec-sections.sh), then~%")
  (format s "#   CURATED from *section-titles* for specs with no tracked document.~%")
  (format s "###############################################################################~%~%")
  (dolist (spec *derived-section-titles*)
    (let* ((spec-key (car spec))
           (spec-meta (cdr (assoc spec-key *spec-meta*)))
           (url-base (getf spec-meta :url-base)))
      (dolist (row (cdr spec))
        (destructuring-bind (number anchor title) row
          (let ((spec-id (concatenate 'string "§" number)))
            (format s "~A a :SpecSection ;~%" (section-iri spec-id spec-key))
            (format s "    rdfs:label \"~A\" ;~%" (escape-ttl-string title))
            (format s "    :sectionNumber \"~A\" ;~%" (escape-ttl-string spec-id))
            (format s "    :belongsToSpec ~A ;~%" (spec-key-to-iri spec-key))
            ;; the section's MINTED IRI (cl-xml-vocabularies/iri), the name the
            ;; reltable and the citation graph use: :Fn31-19-3-5 is
            ;; spec:fn-31#casting-to-union — a join takes this hop, not a
            ;; string operation (narrative iri-minting-2026-10)
            (format s "    <http://www.w3.org/2002/07/owl#sameAs> <~A> ;~%" (iri:spec-iri spec-key anchor))
            (format s "    rdfs:seeAlso <~A#~A> .~%~%" url-base anchor))))))
  (dolist (entry *section-titles*)
    (let* ((key (car entry))           ; (spec-id spec-key)
           (data (cdr entry))
           (spec-id (first key))
           (spec-key (second key))
           (title (getf data :title))
           (anchor (getf data :anchor))
           (sec-iri (section-iri spec-id spec-key))
           (spec-meta (cdr (assoc spec-key *spec-meta*)))
           (url-base (getf spec-meta :url-base))
           (url (concatenate 'string url-base "#" anchor)))
      (format s "~A a :SpecSection ;~%" sec-iri)
      (format s "    rdfs:label \"~A\" ;~%" (escape-ttl-string title))
      (format s "    :sectionNumber \"~A\" ;~%" (escape-ttl-string spec-id))
      (format s "    :belongsToSpec ~A ;~%" (spec-key-to-iri spec-key))
      (when anchor
        (format s "    <http://www.w3.org/2002/07/owl#sameAs> <~A> ;~%" (iri:spec-iri spec-key anchor)))
      (format s "    rdfs:seeAlso <~A> .~%~%" url))))

;;; ===================================================================
;;; cohesion.ttl — ABox for citation edges
;;; ===================================================================

(defun emit-cohesion-ttl (s edges)
  (emit-prologue s "cohesion.ttl"
                 "Auto-generated from spec-cohesion:build-index walking src/.")
  (format s "###############################################################################~%")
  (format s "# TBox — :Citation properties~%")
  (format s "###############################################################################~%~%")
  ;; the rows of the one vocabulary this view's terms are (internal record of 2026-12-02): the
  ;; definitions docs/ontology/specs.ttl carries, not a second copy of them
  (emit-link-vocabulary s (remove-if-not (lambda (row) (member :cohesion (seventh row)))
                                         *link-vocabulary*))
  (format s "###############################################################################~%")
  (format s "# ABox — citation edges (~D total)~%" (length edges))
  (format s "###############################################################################~%~%")
  (emit-citation-edges s edges)
  (emit-document-instances s edges))

(defun emit-document-instances (s edges)
  "Each project page EDGES name by a doc- key (PROJECT-DOCUMENT-KEY-P), once,
   as a :ProjectDocument labelled with its key, sorted by key — so the node
   :declaresDocument names is declared where it is used, not typed by its
   range (internal record of 2026-12-08, decision of 2026-12-08). Nothing is written when none is cited."
  (let ((keys (sort (remove-duplicates
                     (loop for e in edges
                           for k = (and (eq (edge-kind e) :spec-fragment) (edge-spec-key e))
                           when (project-document-key-p k) collect k))
                    #'string< :key #'symbol-name)))
    (when keys
      (format s "###############################################################################~%")
      (format s "# ABox — :ProjectDocument instances (each project page a citation names)~%")
      (format s "###############################################################################~%~%")
      (dolist (k keys)
        (format s "~A a :ProjectDocument ;~%" (document-key-to-iri k))
        (format s "    rdfs:label \"~A\" .~%~%" (escape-ttl-string (string-downcase (symbol-name k))))))))

(defun emit-citation-edges (s edges)
  "Every citation edge, keyed by IDENTITY rather than by position.

   THE SUBJECT USED TO BE `:Cite-N', COUNTED OFF FROM 1, and that made
   the artefact churn out of all proportion to the change: inserting
   ONE citation renumbered every later one, and two new citations in
   src/coercion-kernel/convert.lisp rewrote 7344 lines of this file
   (measured 2026-09-21). A diff that size is not evidence of anything,
   which is the whole complaint — the same defect 61bcb3b removed from
   the linkbase's labels and hrefs, still sitting here one artefact over.

   The identity is the one the linkbase already uses: the file, the
   SITE FRAGMENT (definition plus slug-or-ordinal), and the document and
   section cited. So an insertion moves the citations it actually
   affects — the ones sharing its (file, definition, document, section)
   group, whose ordinals shift — and nothing else.

   THE COLLISION IS ASSERTED, for the reason CITATION-LABELS gives: a
   digest collision would fuse two citations into one subject and the
   graph would read as a smaller corpus rather than as an error."
  (let ((total (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        (ids (make-hash-table :test #'equal)))
    ;; A TITLE is part of the identity (2026-10-02): an XLink-shaped
    ;; citation's title is the sentence it claims, so two citations of one
    ;; anchor quoting different sentences are two NAMED claims, not an
    ;; ordinal pair — and the extractor gives such citations no slug.
    ;; So is the DOCUMENT (2026-10-30, internal record of 2026-10-30): a fragment's spec-id is
    ;; the bare `#anchor', so spec:fn-31#X and spec:fn-40#X quoting the one
    ;; sentence both versions carry — the "unchanged in 4.0" case — were one
    ;; key told apart by an ordinal, which citation-graph refuses.
    ;; So is a REVISION (2026-10-31, internal record of 2026-10-31): spec:fn-40@2026-09-15#X
    ;; and spec:fn-40#X are two claims about two documents. Appended only
    ;; when present, so no unrevisioned citation's key or id moves.
    (flet ((skey (e) (append (list* (edge-file e)
                                    (edge-qualified-function e)
                                    (edge-spec-key e)
                                    (edge-spec-id e)
                                    (and (edge-title e) (list (edge-title e))))
                             (and (edge-revision e) (list :revision (edge-revision e))))))
      (dolist (e edges) (incf (gethash (skey e) total 0)))
      (dolist (e edges)
        (let* ((k (skey e))
               (n (incf (gethash k seen 0)))
               (many (> (gethash k total 0) 1))
               (fragment (site-fragment (edge-qualified-function e) n many
                                        (edge-slug e)))
               (key (and (edge-spec-key e)
                         (format nil "~A~@[@~A~]" (edge-spec-key e) (edge-revision e))))
               (id (if (edge-title e)
                       (stable-label-digest (edge-file e) fragment key
                                            (princ-to-string (edge-spec-id e)) (edge-title e))
                       (stable-label-digest (edge-file e) fragment key
                                            (princ-to-string (edge-spec-id e))))))
          (let ((prev (gethash id ids)))
            (when (and prev (not (equal prev k)))
              (error "emit-cohesion-ttl: citation identity ~A collides between ~S and ~S"
                     id prev k)))
          (setf (gethash id ids) k)
          (emit-citation-edge s e id fragment))))))

(defun emit-citation-placement (s edge)
  "The properties a citation DOCUMENT gives an edge (tools/citation-document.lisp):
WHERE it sits — its site, carrier(s), placement, scope — on what grounds
its spec is believed, and how often its prose mentions it. Edges from
BUILD-INDEX carry none of these keys, so the line scan's Turtle is
unchanged. Split out of EMIT-CITATION-EDGE 2026-10-02 when these clauses
took it into the complexity band."
  ;; WHERE the citation sits, when the edge came from a citation
  ;; document (tools/citation-document.lisp) rather than the line
  ;; scan: the definition by its revision-URI pointer, the carrier, a
  ;; file-level placement, and on what grounds its spec is believed.
  ;; Edges from BUILD-INDEX carry none of these keys, so the committed
  ;; cohesion.ttl is unchanged by this clause.
  (loop for (key property) in '((:site "inSite") (:carrier "carrier")
                                (:placement "placement") (:attribution "attribution")
                                (:scope "scope"))
        for value = (getf edge key)
        ;; an edge collapsed from several mentions lists its :CARRIERS below
        when (and value (not (and (eq key :carrier) (getf edge :carriers))))
          do (format s " ;~%    :~A \"~A\"" property (escape-ttl-string (if (keywordp value) (string-downcase value) value))))
  ;; ONE edge per anchor a definition cites, however often its prose
  ;; mentions it (citation-graph:graph-edges): how often, and where
  (when (getf edge :mentions)
    (format s " ;~%    :mentions ~D" (getf edge :mentions)))
  (dolist (carrier (getf edge :carriers))
    (format s " ;~%    :carrier \"~A\"" (escape-ttl-string carrier))))

(defun emit-citation-edge (s edge id fragment)
  (let* ((spec-id (edge-spec-id edge))
         (kind (edge-kind edge))
         (file (edge-file edge))
         (fn (edge-qualified-function edge))
         (pkg (edge-package edge))
         (cite-iri (format nil ":Cite-~A" id)))
    (format s "~A a :Citation ;~%" cite-iri)
    (format s "    :citationKind \"~A\" ;~%" kind)
    (unless (equal fragment "")
      (format s "    :siteFragment \"~A\" ;~%" (escape-ttl-string fragment)))
    ;; NO :fromLine, since 2026-09-30. It was kept on 2026-09-21 as
    ;; "where to look … nothing else answers it"; :siteFragment names the
    ;; definition and every lookup tool here jumps by name, while the line
    ;; re-staled this file (and failed ontology-freshness) on any edit
    ;; above a citation — 48 lines for one two-lines-to-one edit. :fromFile
    ;; is the unterminated statement the clauses below continue with " ;".
    (format s "    :fromFile \"~A\"" (escape-ttl-string file))
    (when fn
      (format s " ;~%    :fromFunction \"~A\"" (escape-ttl-string fn)))
    (when pkg
      (format s " ;~%    :fromPackage \"~A\"" (escape-ttl-string pkg)))
    (emit-citation-placement s edge)
    ;; The file and the definition as MINTED IRIs (cl-xml-vocabularies/iri),
    ;; beside the literals above: the names the reltable uses, so a join
    ;; with it is IRI equality. The graph is built on demand, so these are
    ;; absolute at IRI:*REVISION* — WORKTREE unless bound to a commit.
    (format s " ;~%    :inFile <~A>" (iri:file-iri file))
    (when (getf edge :site)
      (format s " ;~%    :inDefinition <~A>" (iri:definition-iri file (getf edge :site))))
    ;; a SECTION citation (a ;;; heading) is about each definition under it
    (dolist (member (getf edge :about))
      (format s " ;~%    :about \"~A\"" (escape-ttl-string member)))
    (cond
      ;; For spec-section citations, link to the SpecSection instance
      ;; when we have one in the corpus. Use a path-context resolution
      ;; to pick the right spec.
      ;; A project document is not a specification, so it gets its own
      ;; property rather than a :citesSectionNumber that reads as one.
      ;; This clause must precede nothing and follow nothing in
      ;; particular — what matters is that it exists at all: the default
      ;; branch below emits :citesSectionNumber, a property whose whole
      ;; meaning is "a spec section we could not deep-link".
      ((eq kind :doc-section)
       (format s " ;~%    :inDocument \"~A\"" (escape-ttl-string (edge-document edge)))
       (format s " ;~%    :citesDocumentSection \"~A\""
               (escape-ttl-string (edge-spec-id edge)))
       ;; the same two as IRIs, where the builder resolved them (the
       ;; citation graph does: a document in the tree, a numbered heading)
       (when (getf edge :document-iri)
         (format s " ;~%    :citesDocument <~A>" (getf edge :document-iri)))
       (when (getf edge :section-iri)
         (format s " ;~%    :citesDocumentAnchor <~A>" (getf edge :section-iri))))
      ((eq kind :spec-section)
       ;; EDGE-SPEC-KEY, not FILE-PATH-SPEC: a citation that names its own
       ;; document is believed over the directory it happens to live in.
       (let* ((key (edge-spec-key edge))
              (entry (and key (section-entry spec-id key))))
         (when (edge-declared-spec edge)
           (format s " ;~%    :declaresSpec ~A" (spec-key-to-iri key)))
         (cond
           (entry
            (format s " ;~%    :citesSpecSection ~A"
                    (section-iri spec-id key)))
           (t
            ;; Spec known, section uncurated: just record the section
            ;; number as a string.
            (format s " ;~%    :citesSectionNumber \"~A\""
                    (escape-ttl-string spec-id))))))
      ;; An XLink-shaped citation: the anchor it dereferences, the ROLE
      ;; the site asserts (a typed arc — the linkbase's arcrole), and
      ;; the TITLE it quotes. The anchor IRI joins the spec's own
      ;; cross-reference graph (docs/ontology/anchors.ttl) where the
      ;; fragment is a numbered section, and mints the anchor form the
      ;; same stylesheet uses otherwise.
      ((eq kind :spec-fragment)
       (let ((key (edge-spec-key edge)))
         (when key
           ;; a project page (spec:doc-PAGE#ID) is a :ProjectDocument, not a
           ;; :Spec (internal record of 2026-12-08, decision of 2026-12-08); EMIT-DOCUMENT-INSTANCES
           ;; declares each one cited
           (if (project-document-key-p key)
               (format s " ;~%    :declaresDocument ~A" (document-key-to-iri key))
               (format s " ;~%    :declaresSpec ~A" (spec-key-to-iri key)))
           (format s " ;~%    :citesAnchor ~A" (anchor-iri spec-id key)))
         (when (edge-revision edge)
           (format s " ;~%    :citesRevision \"~A\"" (escape-ttl-string (edge-revision edge))))
         (format s " ;~%    :linkRole \"~A\"" (escape-ttl-string (or (edge-role edge) "cites")))
         (when (edge-title edge)
           (format s " ;~%    :linkTitle \"~A\"" (escape-ttl-string (edge-title edge))))))
      (t
       (format s " ;~%    :citesSectionNumber \"~A\""
               (escape-ttl-string spec-id))))
    (format s " .~%~%")))

(defparameter *spec-documents*
  '((:xslt-30 . "xslt-rec30.xml") (:xslt-20 . "xslt-rec20.xml")
    (:fn-31 . "functions-and-operators-rec31.xml")
    (:fn-30 . "functions-and-operators-rec30.xml")
    (:fn-20 . "functions-and-operators-rec20.xml")
    (:xpath-31 . "xpath-rec31.xml") (:xquery-31 . "xquery-rec31.xml")
    (:ser-31 . "serialization-rec31.xml") (:xdm-31 . "xpath-datamodel-rec31.xml")
    (:xsd-11-2 . "xmlschema11-2-rec.xml") (:xsd-11-1 . "xmlschema11-1-rec.xml")
    (:sparql-query . "sparql-query-rec11.xml")
    (:rdf-xml . "rdf-xml-rec11.xml") (:turtle . "turtle-rec11.xml")
    (:xlink-11 . "xlink-rec11.xml")
    ;; RELAX NG (2026-09-30), the OASIS Committee Specifications.
    (:relaxng . "relaxng-spec-20011203.xml")
    (:relaxng-compact . "relaxng-compact-20021121.xml")
    (:relaxng-dtd-compat . "relaxng-compatibility-20011203.xml")
    (:relaxng-xsd . "relaxng-xsd-20010907.xml")
    ;; THE 4.0 GENERATION, added 2026-09-20 — and this is the FIFTH
    ;; registry a document must be in to be fully citable, which
    ;; b11e6ae missed while naming four. The symptom was silent and
    ;; exactly the kind this project distrusts: 4.0 citations RESOLVED
    ;; (citation-targets green, deep links correct) and simply did not
    ;; appear in the linkbase at all, because a key absent from this
    ;; alist yields no document and the emission skips it. Nothing was
    ;; wrong; something was missing, and a missing row looks like a
    ;; smaller corpus rather than a defect.
    ;;
    ;; Found by a CONTROL: after re-keying the locators, a synthetic
    ;; 40-line insertion left the artefact byte-identical (the result
    ;; this arc wanted) — and so did adding a REAL new citation, which
    ;; is the result no correct artefact can give. A one-sided oracle,
    ;; caught because both arms agreed.
    ;;
    ;; XDM 4.0 is here although it has no derived section table (its
    ;; own numbering is ambiguous — see tools/derived-tables.lisp):
    ;; section citations to it will find no anchor and be skipped,
    ;; which is correct, while a FRAGMENT citation to it can still
    ;; link.
    (:xpath-40 . "xpath-40.xml")
    (:xquery-40 . "xquery-40.xml")
    (:xslt-40 . "xslt-40.xml")
    (:xslt-streaming-40 . "xslt-streaming-40.xml")
    (:fn-40 . "functions-and-operators-40.xml")
    (:ser-40 . "serialization-40.xml")
    (:xdm-40 . "xpath-datamodel-40.xml"))
  "Spec key -> tracked document under specs/, for the linkbase's
   locators. Mirrors tools/spec-queries.lisp's table; this system is
   declared :depends-on () and cannot read that file, so the copy is
   data here and the guard there is what keeps the documents present.")

(defun stable-label-digest (&rest parts)
  "A short, deterministic digest of PARTS, as 16 lowercase hex digits —
   FNV-1a over their UTF-8 bytes.

   FNV-1a AND NOT CL:SXHASH. sxhash is not required to agree between
   images or implementations, and a label that changes when the image
   restarts would make the artefact churn for no reason at all — the
   exact defect this is here to remove, with a harder-to-see cause.
   FNV-1a is twelve lines, has no dependency, and is a pure function of
   the bytes.

   It is not cryptographic and does not need to be: the consumer is a
   uniqueness check over a few thousand keys, and EMIT-LINKBASE-XML
   asserts that no two distinct keys share a digest rather than
   assuming it."
  (let ((hash 14695981039346656037))          ; FNV offset basis, 64-bit
    (dolist (part parts)
      (loop for byte across (cl-xml-vocabularies/text:encode-string (or part ""))
            do (setf hash (logand (* (logxor hash byte) 1099511628211)
                                  #xFFFFFFFFFFFFFFFF)))
      ;; A separator byte, so ("ab" "c") and ("a" "bc") differ.
      (setf hash (logand (* (logxor hash 0) 1099511628211)
                         #xFFFFFFFFFFFFFFFF)))
    (format nil "~(~16,'0X~)" hash)))

(defun citation-anchor (edge)
  "The anchor in the TRACKED DOCUMENT that EDGE cites, or NIL when it
   has none and so cannot be linked.

   A :spec-fragment edge names its anchor directly; a :spec-section
   edge names a section number, which resolves through the derived
   section table. Factored out of EMIT-LINKBASE-XML on 2026-09-20
   because the locator's key now depends on the anchor, and the pre-pass
   that counts keys needs the same answer the emission will use — two
   copies of this `case' would be two chances to disagree about which
   citations are emitted at all."
  (case (edge-kind edge)
    (:spec-fragment (string-left-trim "#" (edge-spec-id edge)))
    (:spec-section
     (let* ((key (edge-spec-key edge))
            (entry (and key (section-entry (edge-spec-id edge) key))))
       (and entry (getf entry :anchor))))
    (t nil)))

(defun revision-document (key revision)
  "The converted file of KEY's REVISION, relative to specs/ (the register's
   path less `specs/': \"drafts/functions-and-operators-40-20260915.xml\"),
   or NIL when specs/drafts/register.xml names no such revision. REVISION is
   what a revisioned citation (the locator form FIND-FRAGMENT-REFS spells
   out; not written here, where it would scan as a citation of its own)
   writes after `@': the draft's own
   date, or 8 or more hex digits of its retrieval SHA-256 — the rule
   tools/spec-drafts.lisp FIND-REVISION applies (internal record of 2026-10-31 S2).

   A TEXT SCAN OF THE REGISTER, NOT A PARSE, because this system is
   :depends-on () and the register's own reader needs the engine. It reads
   three things the register's grammar fixes the shape of — the opening
   tag's key and date, the retrieval's sha256, the converted file's path —
   and citation-targets, which has the engine, judges the citation against
   spec-drafts' answer, so a disagreement between the two is a citation
   the linkbase would point somewhere the check did not look (internal record of 2026-10-31)."
  (let ((register (merge-pathnames "specs/drafts/register.xml" (project-root)))
        (want (string-downcase (string key))))
    (when (and (probe-file register) (plusp (length revision)))
      (flet ((attr (tag name)
               (let* ((at (search (concatenate 'string " " name "=\"") tag))
                      (start (and at (+ at (length name) 3)))
                      (end (and start (position #\" tag :start start))))
                 (and end (subseq tag start end))))
             (tag-at (text at) (subseq text at (or (position #\> text :start at) (length text)))))
        (let ((text (uiop:read-file-string register :external-format :utf-8))
              (hex (and (>= (length revision) 8)
                        (every (lambda (c) (digit-char-p c 16)) revision))))
          (loop for at = (search "<revision " text) then (search "<revision " text :start2 (1+ at))
                while at
                do (let* ((end (or (search "</revision>" text :start2 at) (length text)))
                          (chunk (subseq text at end))
                          (open (tag-at chunk 0))
                          (retrieval (let ((r (search "<retrieval " chunk))) (and r (tag-at chunk r))))
                          (sha (and retrieval (attr retrieval "sha256"))))
                     (when (and (equal (attr open "key") want)
                                (or (equal (attr open "date") revision)
                                    (and hex sha (eql 0 (search (string-downcase revision) sha)))))
                       (loop for f = (search "<file " chunk) then (search "<file " chunk :start2 (1+ f))
                             while f
                             do (let ((tag (tag-at chunk f)))
                                  (when (equal (attr tag "form") "converted")
                                    (let ((path (attr tag "path")))
                                      (return-from revision-document
                                        (if (eql 0 (search "specs/" path)) (subseq path 6) path))))))))))))))

(defun escape-uri-fragment (s)
  "S as a URI fragment: everything outside the unreserved set is
   percent-encoded, except `:' and `/', which are legal in a fragment
   (RFC 3986 §3.5 allows pchar plus `/' and `?') and which carry the
   MEANING here — `:' separates package from symbol, `/' separates a
   function from a slug within it.

   The characters this exists for are real: a qualified name can be
   `xarray:|subarray|', and a vertical bar is not a pchar. Percent-
   encoding it keeps the locator a well-formed URI without flattening
   the CL reader's own escaping, which is part of the identity."
  (with-output-to-string (out)
    (loop for ch across s
          for code = (char-code ch)
          do (if (or (alphanumericp ch)
                     (find ch "-._~:/"))
                 (write-char ch out)
                 (loop for byte across (cl-xml-vocabularies/text:encode-string (string ch))
                       do (format out "%~2,'0X" byte))))))

(defun site-fragment (fn n many &optional slug)
  "The fragment identifying ONE citation site within its file: the
   qualified function name FN, and — when this (file, function,
   document, section) key carries more than one citation — a second
   path segment distinguishing them.

   THAT SECOND SEGMENT IS A SLUG WHEN THE AUTHOR WROTE ONE, AND AN
   ORDINAL OTHERWISE. The ordinal is the placeholder: it says only
   `the second of these', so it moves when a sibling citation of the
   same section is added to the same function. A slug says what the
   use IS — `#check-override-signature/tunnel-params-excluded' — and
   moves for nothing. 429 citations over 234 groups needed a second
   segment when slugs were introduced; the guard names the unslugged
   ones so the list shrinks by authorship rather than by a migration.

   Empty when the citation sits in no named form and needs no
   disambiguation: the file alone is then the honest reference.

   The four cases are here rather than inline in EMIT-LINKBASE-XML
   because that function entered the complexity ratchet's band at cc 22
   when the identity re-key went in, and this `cond' was the densest
   part of it."
  (let ((tail (or slug (and many (princ-to-string n)))))
    (cond ((and fn tail) (format nil "#~A/~A" (escape-uri-fragment fn)
                                 (escape-uri-fragment tail)))
          (fn            (format nil "#~A" (escape-uri-fragment fn)))
          (tail          (format nil "#/~A" (escape-uri-fragment tail)))
          (t             ""))))

(defun citation-labels (edge fn anchor key fragment labels site-key)
  "(values SITE-LABEL SPEC-LABEL) for one citation — XLink labels
   derived from the citation's KEY rather than counted off, and checked
   for collision against LABELS.

   DERIVED, NOT COUNTED, and that is the point. They were `site-1',
   `site-2', … — an ordinal over the whole document — so inserting ONE
   citation renumbered every later one: measured 2026-09-20, adding a
   single citation rewrote 8649 lines of a 1.3 MB artefact for a
   three-line fact. That is the same defect as the line number this
   arc removed, one level up and on a rarer trigger, and a diff that
   size is not evidence. With derived labels the same insertion moves
   3 lines.

   THE FRAGMENT, NOT THE ORDINAL, and that was still wrong until
   2026-09-21. The href had been re-keyed onto the fragment — so a
   slugged site's URL stopped moving — while the LABEL beside it went
   on being digested from `n', the within-site ordinal. Adding a
   citation to a fully slugged group therefore moved the labels of its
   siblings for nothing: half the coordinate removed, the other half
   left in the line above it. The fragment already carries the slug
   when the author wrote one and the ordinal when they did not, which
   is exactly the discrimination a label needs.

   THE COLLISION IS ASSERTED. A digest collision would silently fuse
   two citations into one arc pair, and the artefact would read as a
   smaller corpus rather than as an error — the failure this project
   distrusts most."
  (let ((site-label (format nil "site-~A"
                            (stable-label-digest (edge-file edge) fn (string key)
                                                 anchor fragment)))
        (spec-label (format nil "spec-~A"
                            (stable-label-digest (string key) anchor
                                                 (edge-file edge) fn
                                                 fragment))))
    (let ((prev (gethash site-label labels)))
      (when (and prev (not (equal prev site-key)))
        (error "emit-linkbase-xml: label ~A collides between ~S and ~S"
               site-label prev site-key))
      (setf (gethash site-label labels) site-key))
    (values site-label spec-label)))

(defun emit-linkbase-xml (s edges)
  "docs/ontology/citation-linkbase.xml — the citation graph as ONE XLink
   1.1 extended link. Per citation: a locator for the citing code site,
   a locator for the specification anchor (the tracked document's own
   id, with the spec as xlink:role), and an arc from site to anchor
   whose xlink:arcrole is the ROLE the site asserts and whose
   xlink:title is the phrase it quotes. Every :spec-fragment edge is
   here; a :spec-section edge is here when its section has a derived
   anchor.

   THE SITE LOCATOR ADDRESSES AN IDENTITY, NOT A COORDINATE (2026-09-20;
   until then it was an RFC 5147 text fragment, `#line=N'):

       ../../src/eval/eval.lisp#CL-XML-VOCABULARIES/EVAL::xpath-value-compare

   the qualified function name, which the code itself defines and which
   EDGE-QUALIFIED-FUNCTION already computed — it was being written into
   xlink:title while the href carried the line. The identifier that does
   not move sat beside the one that does, in the wrong field.

   WHY IT HAD TO CHANGE. Adding 117 lines to
   src/coercion-kernel/convert.lisp (the 371961f version-switch work)
   rewrote every locator below the insertion, a 48-line diff in a 1.3 MB
   tracked artefact for functions that did not change. Three costs, the
   last decisive: the artefact churns on edits that do not touch its
   subject; `ontology-freshness' reds for a non-event, training its
   reader to regenerate without looking; and THE DIFF STOPS BEING
   EVIDENCE — the point of tracking a derived artefact is that its diff
   shows what changed about the subject, and renumbering hides the one
   locator that really moved. See
   memory:feedback_references_to_identities_not_coordinates.

   WHAT THE KEY DISAMBIGUATES, measured over the 2784 arcs before the
   change: 2023 citations sit in (file, function) groups of more than
   one, and 1594 of those still differ in the SECTION they cite — the
   ARC carries that, so the locator never had to. (file, function,
   section) separates 2355 of 2784 on its own. The residue is 429
   citations over 234 groups: the same function citing the same section
   more than once, which is a repeated USE.

   THOSE GET AN ORDINAL, `#fn/2', until they get a SLUG. The ordinal is
   a weak coordinate and is meant to be temporary: it moves only when a
   sibling citation of the SAME section in the SAME function is added or
   removed, never on an unrelated edit, so it does not reintroduce the
   churn. A slug — `#fn/nan-before-compare', naming the purpose of that
   use — is authored at the point of use and is stable under everything
   else; it goes in the second path segment. Slugs are not written here
   by hand, and their EDITS belong to an API, because references point
   at them: renaming one is a refactor, not an edit.

   A citation inside no named form (241 of them: file headers,
   top-level comments) addresses the FILE. Coarse and stable beats
   precise and moving, and it is stated rather than faked.

   NO LINE NUMBER IS EMITTED AT ALL, deliberately — not even as a
   `hint' attribute, which would have preserved exactly the churn this
   change removes. A reader who wants to jump has `code-document',
   `cg:', `sm:' and `clgrep', all keyed by name.

   WHY AN XLINK LINKBASE BESIDE THE TURTLE. cohesion.ttl is the graph
   for a reasoner; this is the same graph as the W3C's own link model,
   out-of-line because we never edit a W3C document — the arcs are
   asserted from our side. David, 2026-09-04: an XLink carries the
   context a reader may explore when the need arises, and XLink
   fluency plus a public implementation is a stated aim of this
   project; this file is the first artefact of it, and the first
   consumer is the citation graph itself."
  (format s "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
  (format s "<!-- GENERATED FILE, DO NOT EDIT: cl-xml-vocabularies/spec-cohesion:emit-ontology-ttl writes it from the citation index over src/. -->~%")
  (format s "<linkbase xmlns:xlink=\"http://www.w3.org/1999/xlink\" xlink:type=\"extended\"~%          xlink:title=\"cl-xml-vocabularies: code sites citing the tracked specifications\">~%")
  ;; PRE-PASS. An ordinal is only emitted where the key would otherwise
  ;; collide, so the key of a citation depends on the whole edge set,
  ;; not on the citation alone. Counting first is what lets the common
  ;; case — 85% of citations — carry no ordinal at all.
  (let ((seen (make-hash-table :test #'equal))
        (total (make-hash-table :test #'equal))
        (labels (make-hash-table :test #'equal))
        (i 0))
    ;; THE DOCUMENT IS IN THE KEY (2026-10-30, internal record of 2026-10-30): two documents
    ;; share many an anchor id (func-normalize-unicode in F&O 3.1 and 4.0),
    ;; and a site citing both is two citations, not an ordinal pair.
    ;; AND THE REVISION, when one is named (2026-10-31, internal record of 2026-10-31): the arc
    ;; then goes to THAT revision's file (REVISION-DOCUMENT), and a revision
    ;; the register does not hold has no file and so no arc — citation-targets
    ;; is where it is refused.
    (labels ((site-key (edge anchor)
               (list* (edge-file edge) (edge-qualified-function edge)
                      (edge-spec-key edge) anchor
                      (and (edge-revision edge) (list (edge-revision edge)))))
             (document (edge key)
               (and key (if (edge-revision edge)
                            (revision-document key (edge-revision edge))
                            (cdr (assoc key *spec-documents*)))))
             (emitted-p (edge anchor)
               (let ((key (and anchor (edge-spec-key edge))))
                 (and key anchor (plusp (length anchor))
                      (document edge key)))))
      (dolist (edge edges)
        (let ((anchor (citation-anchor edge)))
          (when (emitted-p edge anchor)
            (incf (gethash (site-key edge anchor) total 0)))))
      (dolist (edge edges)
        (let* ((kind (edge-kind edge))
               (key (edge-spec-key edge))
               (file (document edge key))
               ;; the spec's name as the labels and the locator's role carry
               ;; it: KEY, or KEY@REV for a revisioned citation
               (named (and key (format nil "~A~@[@~A~]" key (edge-revision edge))))
               (anchor (citation-anchor edge))
               (role (if (eq kind :spec-fragment)
                         (or (edge-role edge) "cites")
                         "cites"))
               (title (and (eq kind :spec-fragment) (edge-title edge))))
          (when (and file anchor (plusp (length anchor)))
            (incf i)
            (let* ((fn (edge-qualified-function edge))
                   (skey (site-key edge anchor))
                   (n (incf (gethash skey seen 0)))
                   (many (> (gethash skey total 0) 1))
                   (fragment (site-fragment fn n many (edge-slug edge))))
              (multiple-value-bind (site-label spec-label)
                  (citation-labels edge fn anchor named fragment labels skey)
                (format s "  <locator xlink:type=\"locator\" xlink:label=\"~A\" xlink:href=\"../../~A~A\"/>~%"
                        site-label (escape-xml-attribute (edge-file edge)) fragment)
                (format s "  <locator xlink:type=\"locator\" xlink:label=\"~A\" xlink:href=\"../../specs/~A#~A\" xlink:role=\"urn:x-cl-xml-vocabularies:spec:~(~A~)\"/>~%"
                        spec-label file (escape-xml-attribute anchor) named)
                (format s "  <arc xlink:type=\"arc\" xlink:from=\"~A\" xlink:to=\"~A\" xlink:arcrole=\"urn:x-cl-xml-vocabularies:role:~A\"~@[ xlink:title=\"~A\"~]/>~%"
                        site-label spec-label role
                        (and title (escape-xml-attribute title)))))))))
    (format s "</linkbase>~%")))

(defun escape-xml-attribute (s)
  "S as XML attribute content: ampersand, the angle brackets and the
   double quote escaped; everything else, curly quotes included, as is."
  (with-output-to-string (out)
    (loop for c across s do
      (case c
        (#\& (write-string "&amp;" out))
        (#\< (write-string "&lt;" out))
        (#\> (write-string "&gt;" out))
        (#\" (write-string "&quot;" out))
        (t (write-char c out))))))

;;; ===================================================================
;;; IRI helpers
;;; ===================================================================

(defun spec-key-to-iri (key)
  "Map :sparql-query → :Spec-SparqlQuery, etc. — the IRI form used
   throughout the ontology."
  (format nil ":Spec-~A" (canonicalise-key-name key)))

(defun project-document-key-p (key)
  "Is KEY (a keyword) a project page's citation key, `doc-PAGE' — the
   spelling tools/doc-copies.lisp's PAGE-KEY gives a docs/techniques/ page —
   and no specification's (*SPEC-META*)? Read from the spelling because this
   system cannot load doc-copies (internal record of 2026-12-08, decision of 2026-12-08)."
  (and key
       (not (assoc key *spec-meta*))
       (let ((name (symbol-name key)))
         (and (> (length name) 4) (string= "DOC-" name :end2 4)))))

(defun document-key-to-iri (key)
  "Map :doc-joins → :ProjectDocument-DocJoins — a project page's node, a
   :ProjectDocument, as SPEC-KEY-TO-IRI names a specification's (internal record of 2026-12-08,
   decision of 2026-12-08). Its anchors keep ANCHOR-IRI's :DocJoins-anchor-ID form."
  (format nil ":ProjectDocument-~A" (canonicalise-key-name key)))

(defun section-iri (spec-id spec-key)
  "Build a stable IRI for a (spec-id, spec-key) pair. Replaces § and
   . in the section number with hyphens so the IRI is well-formed."
  (format nil ":~A-~A"
          (canonicalise-key-name spec-key)
          (canonicalise-section-id spec-id)))

(defun anchor-iri (spec-id spec-key)
  "The IRI of the anchor a :spec-fragment citation dereferences —
   SPEC-ID is `#fragment'. A fragment that is a numbered section's
   anchor (a row of *DERIVED-SECTION-TITLES*) gets that section's IRI,
   so the code site joins the node the spec's own cross-reference
   graph (docs/ontology/anchors.ttl) already uses; any other fragment
   gets the `:Key-anchor-id' form the same stylesheet mints for
   unnumbered anchors."
  (let* ((fragment (string-left-trim "#" spec-id))
         (row (find fragment (cdr (assoc spec-key *derived-section-titles*))
                    :key #'second :test #'string=)))
    (if row
        (section-iri (first row) spec-key)
        (format nil ":~A-anchor-~A" (canonicalise-key-name spec-key) fragment))))

(defun canonicalise-key-name (key)
  "Map a Lisp keyword like :sparql-query to a CamelCase IRI fragment
   like SparqlQuery."
  (let ((name (symbol-name key))
        (out (make-string-output-stream))
        (next-up t))
    (loop for c across name do
      (cond
        ((char= c #\-) (setf next-up t))
        (next-up (write-char (char-upcase c) out) (setf next-up nil))
        (t (write-char (char-downcase c) out))))
    (get-output-stream-string out)))

(defun canonicalise-section-id (spec-id)
  "Map '§17.3' to '17-3', '§3.1.3' to '3-1-3'."
  (let ((out (make-string-output-stream)))
    (loop for c across spec-id do
      (cond
        ((or (char= c #\§) (char= c #\Space)) nil)
        ((char= c #\.) (write-char #\- out))
        (t (write-char c out))))
    (get-output-stream-string out)))

(defun escape-ttl-string (s)
  "Minimal Turtle string escape. Replaces backslash, double-quote, and newline."
  (with-output-to-string (out)
    (loop for c across s do
      (case c
        (#\\ (write-string "\\\\" out))
        (#\" (write-string "\\\"" out))
        (#\Newline (write-string "\\n" out))
        (#\Return (write-string "\\r" out))
        (t (write-char c out))))))

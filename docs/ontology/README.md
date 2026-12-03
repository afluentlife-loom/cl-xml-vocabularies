# Codebase Ontology

The codebase modelled as an RDFS/OWL knowledge graph — queryable by
the codebase's own SPARQL evaluator.

## What's here

| File | Source | Content |
|---|---|---|
| `patterns.ttl` | Hand-written | TBox (Pattern / ArchitecturalPattern / MethodologyPattern classes + properties) + ABox (instances of each pattern: EqualityDispatcher, EbvDispatcher, etc.) |
| `specs.ttl` | **Generated** by `spec-cohesion:emit-ontology-ttl` | TBox: every term the project's emitters write, each defined once with its emitter (`spec-cohesion:*link-vocabulary*`) + ABox: Spec / SpecSection populated from `src/spec-cohesion/corpus.lisp` |
| `queries.rq` | Hand-written | Example SPARQL queries — patterns, arcs |

**The citation graph is not a file here.** Every spec citation in the
source, as `:Citation` triples, is built ON DEMAND from the source by
`tools/citation-graph.lisp` (system `cl-xml-vocabularies/citation-graph`):
each source file's citation document (`tools/citation-document.lisp`,
checked by `tools/citation/citations.rnc` and `citations.sch`) is read back
and emitted, about 1.4 s for the whole tree. Until 2026-10-02 it was
`cohesion.ttl` beside these files — with `citation-linkbase.xml`,
`audit-report.md` and `docs/spec-coverage.md` — committed and inspected at
the gate for staleness; those were retired (narrative
citation-graph-on-edit-2026-10). `(citation-graph:write-views)` renders all
four into the gitignored `build/citation-views/` for a reader who wants files.

The hand-written `patterns.ttl` is the conceptual heart.

## Quick start

From the REPL:

```lisp
(ql:quickload :cl-xml-vocabularies/sparql-dawg)

;; Load the two files into one graph (for the citations, see below)
(defvar *g* (cl-xml-vocabularies/rdf:make-graph))
(dolist (path '("docs/ontology/patterns.ttl"
                "docs/ontology/specs.ttl"))
  (with-open-file (s path :direction :input :external-format :utf-8)
    ;; :base-iri — patterns.ttl names files RELATIVELY (@base <../../>), so
    ;; the reader supplies the revision it is reading: here the working tree.
    ;; Without it a :locatedIn stays a relative IRI and joins nothing.
    (let ((parsed (cl-xml-vocabularies/rdf:read-turtle
                   s :base-iri (concatenate 'string
                                 (cl-xml-vocabularies/iri:revision-base) path))))
      (cl-xml-vocabularies/rdf:do-triples (tr parsed)
        (cl-xml-vocabularies/rdf:graph-add-triple
         *g* (cl-xml-vocabularies/rdf:triple-subject tr)
             (cl-xml-vocabularies/rdf:triple-predicate tr)
             (cl-xml-vocabularies/rdf:triple-object tr))))))

;; Build a dataset and run queries under :rdfs regime
(let ((ds (cl-xml-vocabularies/rdf:make-dataset :default-graph *g*))
      (cl-xml-vocabularies/sparql::*sparql-entailment-regime* :rdfs)
      (q (cl-xml-vocabularies/sparql:parse-sparql
          "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
           SELECT ?inst ?var WHERE {
             ?inst a :StrictModeToggle ;
                   :forVariable ?var .
           }")))
  (cl-xml-vocabularies/sparql:eval-s-sparql q :dataset ds))
;; ⇒ The four Strict-Mode Toggle instances we've shipped.
```

The citations, built from the source and queried:

```lisp
(asdf:load-system "cl-xml-vocabularies/citation-graph")
(citation-graph:query :by-section)   ; every site citing SPARQL §17.3
(citation-graph:query :unattached)   ; citations outside every definition, by file
(citation-graph:query "PREFIX : <https://afluentlife.com/cl-xml-vocabularies/ontology/>
                       SELECT ?site WHERE { ?c :carrier \"docstring\" ; :inSite ?site }")
```

`citation-graph:*queries*` lists the named queries.

## What this enables

**Pattern queries via the codebase's own evaluator.** The patterns we
document in `docs/patterns/*.md` are now also queryable as data. The
4 strict-mode toggles, the 3 decision-table consolidations, the 3
hook-registration instances, etc. — each is an addressable graph
node.

**Cross-codebase citation queries.** The citation graph links
every `§N.N` citation in any source file to a `:SpecSection`
instance, and to the definition that holds it. SPARQL queries like "show me every site citing
SPARQL §17.3" work against the graph rather than requiring grep.

**RDFS entailment integration.** Pattern subclass hierarchies use
`rdfs:subClassOf`; queries under the `:rdfs` entailment regime
automatically traverse the class hierarchy. Asking for instances of
`:Pattern` returns instances of any subclass (including the
specific pattern classes like `:DecisionTableConsolidation`).

**Self-referential metadata.** Session arcs (`:ArcEqualityConsolidation`,
`:ArcEntailmentRegime`, etc.) are themselves graph nodes with
`:methodology`, `:deltaTests`, `:resetPoint` properties. The session
history is queryable.

## Schema overview

```
Pattern
├── ArchitecturalPattern
│   ├── DecisionTableConsolidation  (3 instances)
│   ├── StrictModeToggle            (4 instances)
│   └── LayeredHookRegistration     (3 instances)
├── MethodologyPattern
│   └── BisectableRefactorChain     (3 arcs)
└── DocumentationPattern  (no instances yet)

PatternInstance — properties:
  :locatedAt        → file path
  :forVariable      → dynamic-var name (for toggles / hooks)
  :introducedIn     → SessionArc
  rdf:type          → specific pattern class

SessionArc — properties:
  :methodology      → MethodologyPattern
  :resetPoint       → "stash@{N}"
  :deltaTests       → integer (conformance test gain)

Spec / SpecSection — properties:
  :belongsToSpec    → Spec
  :sectionNumber    → "§N.N.N"
  rdfs:seeAlso      → W3C URL with anchor

IRIs — ONE minting module, `cl-xml-vocabularies/iri` (src/iri/iri.lisp):
  a file / definition   rev:<repo>@<revision>/<path>[#<pointer>]
                        (committed files write it RELATIVE: <path>#<pointer>)
  a spec section        spec:<key>#<anchor>
  :SpecSection / :SpecAnchor owl:sameAs their spec: IRI; a :Citation's
  :inFile / :inDefinition and a PatternInstance's :locatedIn are file and
  definition IRIs — the names the reltable uses, so joins are IRI equality.

Citation — properties (built on demand, tools/citation-graph.lisp):
  :citesSpecSection → SpecSection
  :fromFile         → file path
  :fromFunction     → the containing definition's name
  :siteFragment     → the site's identity within its file
  :inSite           → the containing definition's revision-URI pointer
  :carrier          → docstring / comment / comment-above / string
  :placement        → header / detached (outside every definition)
  :attribution      → declared / document / path / none
  :citationKind     → :spec-section / :doc-section / :spec-fragment /
                      :grammar-anchor / :test-id
```

## Every term an emitter writes is defined here

The terms the project writes into a graph or a linkbase — the citation
graph's properties, the citation roles (`cites`, `implements`, `confirms`,
`sharpens`, `gap`, `artefact`) as arcroles, the reltable's and the literate
server's roles and arcroles, the changesets' arcroles, the test-outcome
graph's terms, and `:quotes`, the relation each row of
`data/spec-links.sexp` holds — are each defined ONCE, in `specs.ttl`'s TBox
(or, for the anchor graph's own five, in `anchors.ttl`): a kind, a label
where it helps, its domain and range where they apply, `:emittedBy` naming
the file and function that writes it, and a definition. The table they are
rendered from is `spec-cohesion:*link-vocabulary*`; the citation graph's
own view renders the same rows rather than a second copy.

`tools/ontology-terms.lisp` holds it: it reads what each emitter writes
(rendering the ones a gate image can render, reading the XLink emitters'
declared vocabularies — `reltable:+terms+`, the literate server's
`+arcroles+` — and the rest from their text) and the `ontology-freshness`
suite's `terms-defined` cell fails on a term no file here defines, one
defined twice, or one without its definition or emitter (internal record plan-0714).

The link kind `tests` is the test-outcome graph's `:testsSpecAnchor` (a
catalogue's test set to the anchor it tests); the literate server's
`exercised-by` relates code to the cases that run it.

## Regeneration

When source citations change, nothing is regenerated: the citation
graph is built from the source each time it is asked for.

When the section tables change:

```bash
sbcl --non-interactive --eval '(asdf:load-system "cl-xml-vocabularies/spec-cohesion")' --eval '(cl-xml-vocabularies/spec-cohesion:emit-ontology-ttl)'
```

Writes `docs/ontology/specs.ttl` (and, untracked, the line-scanned
`cohesion.ttl` + linkbase views into `build/citation-views/`). Run it from the
project root; it is the same command those files print in their own
headers, off one definition (`spec-cohesion:regen-command`). The
`load-system` line is not optional dressing — spec-cohesion is a system
of its own and `cl-xml-vocabularies/impl` does not bring it, so without
that line the call dies at READ time on a package that does not exist
yet. Freshness is asserted by the `ontology-freshness` suite in
`tools/verify-everything.lisp`.

When pattern definitions or instances change, hand-edit `patterns.ttl`.

## What this DOESN'T require

- **OWL reasoning**: every query in `queries.rq` works under `:rdfs`
  regime. OWL features like `owl:TransitiveProperty`,
  `owl:SymmetricProperty`, `owl:Restriction`, etc. would unlock
  richer queries (Tier 2 in the project plan), but Tier 1 lands
  without them.
- **External tools**: no Protégé, no Apache Jena, no Virtuoso. The
  same code that passes 420/430 of the SPARQL DAWG corpus is
  evaluating these queries.
- **Network access**: the W3C URLs in `rdfs:seeAlso` are advisory.
  Queries don't dereference them.

## Composition with other architectural pieces

- The hand-written `patterns.ttl` mirrors the prose pattern docs in
  `docs/patterns/`. Both are sources of truth; the Turtle form is the
  machine-queryable companion to the markdown form.
- The auto-generated `specs.ttl` mirrors `src/spec-cohesion/corpus.lisp`.
  Editing the corpus's `*section-titles*` list and regenerating
  produces a fresh ontology.
- The citation graph is the spec-cohesion edges placed by the citation
  documents, built from the source when asked. Its correctness is
  asserted by the gate suites `citation-document` (the documents and
  their two schemas) and `citation-graph` (the graph against the
  documents, and SPARQL against Schematron), not by comparing a stored
  copy.

## What's deferred to Tier 2

The Tier 2 arc (from the project plan) would add OWL 2 RL reasoning to
the SPARQL evaluator. The `patterns.ttl` already uses OWL-shaped
axioms (`owl:SymmetricProperty` is mentioned in comments) — once OWL
RL is implemented, those axioms become enforceable: querying for
"patterns symmetric to :StrictModeToggle" returns the inverse
direction automatically rather than requiring both directions to be
asserted by hand.

Tier 3 (self-modeling architecture via MCP-style queryable endpoints)
is explicitly future work.

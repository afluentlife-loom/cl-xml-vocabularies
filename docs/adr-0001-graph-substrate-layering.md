# ADR-0001: Graph substrate — property-graph/layered base, RDF and LPG as projection layers

<!-- audience: contributor -->

**Status:** Proposed
**Date:** 2026-07-02
**Deciders:** David Hart

## Context

The code-map tooling (`code-graph`, `type-graph`, `source-map`) and the `rdf`/`sparql`
subsystems store facts as RDF triples. Grounded by inspection of the live image:

- `rdf:triple` = `{subject, predicate, object}` — bare, flat; edges are predicates with
  **no properties**.
- `rdf:graph` = `{triples, spo, pos, osp, size}` — a triple store with three permutation
  indexes.
- `code-graph:*graph*` **is** an `rdf:graph` — the code map is stored as raw triples.
- **No RDF-star** (no quoted/embedded-triple classes exist).

So the fact model sits at the maximally *decomposed* end. Forces in play:

- **Vendor gravity.** PostgreSQL (Apache AGE / SQL-PGQ) and Neo4j (Cypher / GQL) are
  labeled-property-graph (LPG) native. ISO **GQL** (2024) and **SQL/PGQ** (SQL:2023)
  standardize LPG querying. Riding vendor tooling/analytics/visualization from an
  RDF-only substrate is a genuine impedance mismatch.
- **Edge properties.** The code map wants edge metadata (call count, call site, dispatch
  specificity). RDF can only carry these via reification / RDF-star; the current model
  cannot hold them without extra triples and likely drops them today.
- **RDF earns its keep.** RDFS/OWL entailment is present and used — the `type-graph`
  subtype/supertype closure is transitive `subClassOf`. SPARQL is the current query
  surface (`cg:query`).
- **Design philosophy.** The codebase already uses pluggable backends everywhere
  (navigator: cxml/stp/sxml; regex: pcre2/ppcre/native) and has a layered-datum module
  (`cl-xml-vocabularies/layered`, after *Software Design for Flexibility* ch.6). An LPG
  element (node/edge = base identity + property map) is **structurally a layered datum**
  (base + layer→value); RDF-star is RDF converging on that shape; and `emit-triple` /
  `do-triples` is an existing projection seam — RDF already functions as an index/query
  *view*, even though it is currently also the substrate.

## Decision

Adopt a **property-graph / layered-datum base fact model** as the canonical substrate,
with RDF/SPARQL and LPG as **pluggable projection layers** over it:

- **Base:** node = `id + label + property-layers`; edge = `(src, dst, type) + property-layers`;
  edge properties *are* annotation layers, built on `cl-xml-vocabularies/layered`.
- **RDF/SPARQL projection:** `emit-triple` over the base; retains SPARQL + RDFS/OWL
  entailment. The existing triple store becomes one materialized view/index, not the
  substrate.
- **LPG projection:** Cypher/CSV (Neo4j) and AGE / SQL-PGQ (Postgres) emitters; edge
  properties native.

"Layer RDF over the property graph" — projecting *down* to triples (decomposition) is
mechanical; assembling edges-with-properties *up* from triples is not. This is why the
direction is RDF-over-LPG, and why it is one coherent flexibility exercise rather than a
data-store swap.

## Options Considered

### Option 1: Status quo — triple-native
| Dimension | Assessment |
|-----------|------------|
| Complexity | Low (no change) |
| Vendor alignment | None |
| Edge properties | Only via reification; effectively absent |
| Entailment / SPARQL | Retained |
| Migration cost | Zero |
| Reversibility | n/a |

**Pros:** nothing to build. **Cons:** the friction stands; edge metadata stays lost; no path to Postgres/Neo4j tooling.

### Option 2: RDF-star + SPARQL-star only
| Dimension | Assessment |
|-----------|------------|
| Complexity | Medium (must build RDF-star; none today) |
| Vendor alignment | None (still SPARQL-only) |
| Edge properties | Yes, within RDF (`<< s p o >> prop val`) |
| Entailment / SPARQL | Retained + extended |
| Migration cost | Low–medium, one store |
| Reversibility | High |

**Pros:** closes ~80% of the edge-property gap in one store, standards-based. **Cons:** zero vendor alignment; RDF-star engine work; still no Cypher/GQL/AGE.

### Option 3: Property-graph/layered base + RDF + LPG projections *(proposed)*
| Dimension | Assessment |
|-----------|------------|
| Complexity | Medium–high (base model + two emitters) |
| Vendor alignment | Full (Neo4j, AGE/SQL-PGQ) |
| Edge properties | Native (annotation layers) |
| Entailment / SPARQL | Retained (RDF as a layer) |
| Migration cost | Medium, staged behind the emit/do seam |
| Reversibility | High early, committing at the base-model step |

**Pros:** keeps everything RDF gives *and* aligns with vendors *and* embodies the layering/flexibility thesis; one base feeds many query surfaces. **Cons:** two projections to keep consistent; a base model + emitters to maintain.

### Option 4: LPG-native store, RDF export only
| Dimension | Assessment |
|-----------|------------|
| Complexity | High (rewrite) |
| Vendor alignment | Full |
| Edge properties | Native |
| Entailment / SPARQL | **Lost/re-implemented** (RDFS/OWL not native to LPG) |
| Migration cost | High |
| Reversibility | Low |

**Pros:** maximal vendor alignment. **Cons:** sacrifices the entailment the type-graph uses and the SPARQL surface the code-tools use; biggest, least reversible move.

## Trade-off Analysis

The crux is *edge properties + vendor alignment* versus *preserving entailment/SPARQL +
migration cost*. Option 2 is cheapest and fixes edge properties but buys no vendor
alignment. Option 4 buys alignment but sacrifices entailment/SPARQL and is the largest
rewrite. Option 3 is the only one that keeps RDF's value (as a layer), aligns with the
LPG vendors, and matches the codebase's own backend-pluggable, layered design — at the
cost of a base model and emitters, most of which lands behind the *existing*
`emit-triple`/`do-triples` seam. Option 2 is best seen not as a rival but as a **tactical
sub-step**: if edge properties alone are urgent, RDF-star can land first and be subsumed
when the base model arrives.

## Consequences

- **Easier:** native edge properties; Postgres/Neo4j tooling (GDS, Bloom, AGE); one base
  model feeding multiple query surfaces; the layering thesis made concrete; richer
  code-map edge facts.
- **Harder:** two projections to keep consistent; a base graph model + emitters to build
  and maintain; per-projection semantics for query results.
- **Revisit:** whether the RDF triple store stays a *live* materialized view or becomes
  on-demand; whether to add SPARQL-star; performance of the layered base vs. the current
  indexed triple store; whether LPG eventually becomes the primary query surface with
  SPARQL retained for interop/inference only.

**Reversibility:** high at the start — the first step (project *existing* triple facts to
LPG) is pure addition and changes no substrate. The committing step is the base-model
refactor, which stages behind the `emit-triple`/`do-triples` boundary.

## Grounding update (2026-07-02)

The code-graph's **entire** predicate vocabulary is two IRIs — `urn:clcg:calls` (edge)
and `urn:clcg:in-package` (node property) — confirmed by
`SELECT DISTINCT ?p WHERE { ?s ?p ?o }`. Consequences:

- **Edge metadata is absent, not reified.** No call-count/site today. So RDF-star
  (Option 2) addresses a *latent* need, not a present one — **deprioritized**.
- **`code-graph` uses ~none of RDF's power** (2 predicates, no entailment — the RDFS/OWL
  inference is in the *separate* `type-graph`). It is a bare directed graph in RDF
  clothing → the **ideal first LPG-migration target**: lowest risk, and it immediately
  gains the ability to carry `calls` edge properties.
- **Staged migration:** move `code-graph` to the layered/LPG base first; keep
  `type-graph` on RDF (it uses entailment) until later.
- **Reference impl (plain Postgres, no extension):** `nodes(id, label, properties JSONB)`
  + `edges(src, dst, type, properties JSONB)` + recursive-CTE traversal. The JSONB
  `properties` column *is* the annotation-layer bag. Apache AGE/openCypher is the
  alternative if Cypher ergonomics are wanted.

## Action Items

1. [x] Confirm whether `code-graph` drops edge metadata — **done: yes, absent (bare `calls`); RDF-star deprioritized.**
2. [ ] Prototype the call graph as a relational LPG in Postgres (`nodes`/`edges` + JSONB properties + recursive CTE) — reversible, no base change; evaluate ergonomics on real data. (Local Postgres available.)
3. [ ] Define the base graph protocol (node/edge as layered datum; edge properties = annotation layers) over `cl-xml-vocabularies/layered`.
4. [ ] Re-express `emit-triple` as one projection over the base; keep the triple store as a materialized index/view.
5. [ ] Add an LPG emitter (Neo4j Cypher/CSV; Postgres AGE / SQL-PGQ) as a second projection.
6. [ ] Decide RDF-star/SPARQL-star (tactical, one-store) vs. base-model (strategic) sequencing.
7. [ ] Verify the `type-graph` subtype closure still works through the RDF projection after the refactor.

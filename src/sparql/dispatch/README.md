# Value-level decision-table dispatchers

Each file in this directory is a single decision table for one
semantic concern. The pattern: docstring decision table at the top,
hot-path-first cond ladder below, mode keyword (or `*foo-mode*`
dynamic var) when one concept has multiple spec-defined variants.

## Files

| File | Concern | Spec |
|---|---|---|
| `equality.lisp` | Six varieties of "equal" — RDFterm-equal, value-equal (with type-error semantics), ORDER BY ordering | §17.3, §17.4.1.7, §15.1 |
| `ebv.lisp` | Effective Boolean Value with mode keyword for XPath vs SPARQL semantics | §17.2, F&O §3.5 |

## The pattern (with `equality.lisp` as the canonical example)

```
;;;; Decision table (§17.3 + §17.4.1.7 + §15.1):
;;;;
;;;;   LHS \ RHS  | IRI    | BNode  | Literal
;;;;   ---------- | ------ | ------ | -------
;;;;   IRI        | str=   | INCOMP | INCOMP
;;;;   BNode      | INCOMP | label= | INCOMP
;;;;   Literal    | INCOMP | INCOMP | →literal-table
;;;;
;;;; literal-table:
;;;;   Both numeric                   → value (tm:= after promotion)
;;;;   Both lang-tagged, same lang    → lex=
;;;;   ... (full table continues)
;;;;
;;;; INCOMP becomes:
;;;;   :rdfterm  → NIL    (false; never errors)
;;;;   :value    → SIGNAL sparql-type-error
;;;;   :order    → fall back to cross-kind ordering

(defun %rdf-compare (a b &key (mode :value))
  ;; Hot path first — numeric vs numeric is ~80% of FILTER traffic.
  (cond
    ((and (numberp a) (numberp b))
     (cond ((cl:= a b) :equal) ((cl:< a b) :less) (t :greater)))
    ...))

(defun rdfterm-equal-p (a b)
  (eq (%rdf-compare a b :mode :rdfterm) :equal))

(defun sparql-value-equal (a b)
  (case (%rdf-compare a b :mode :value)
    (:equal t) ((:less :greater) nil)
    (:incomp (error 'sparql-type-error ...))))
```

Three properties:

1. **The decision table is the docstring.** When the spec drifts
   (RDF 1.2, SPARQL 1.2), edit the table comment first; the cond
   ladder follows.

2. **Hot path is the first cond arm.** Common cases hit one or two
   `numberp` checks before falling to the rare-case dispatch.

3. **Mode keyword distinguishes spec variants.** One dispatcher
   handles all variants of a concept; the entry points are thin
   shims that pre-set the mode and translate the dispatcher's
   `:equal` / `:less` / `:greater` / `:incomp` result into the
   variant's expected return shape.

## What lands here in future

The pattern fits *value-level decisions with multiple spec-defined
variants*. Candidates:

- **`update.lisp`** — SPARQL Update operations (CLEAR, DROP, COPY,
  MOVE, ADD, INSERT, DELETE) as a decision table over the
  (default-graph, named-graphs) state. Seven ops fit on one screen.
- **`entailment.lisp`** — entailment regimes (simple, RDFS, OWL-RL)
  routed through a `*sparql-entailment-regime*` dynamic var. The
  BGP matcher consults the var to decide which triples to consider
  (asserted only, vs. closure-extended).

## What doesn't belong here

Things that aren't decision-table-shaped, even if value-level:

- `builtins.lisp` (in the parent dir) is a function *library*, not a
  dispatcher. Each builtin has its own semantics; they don't share a
  decision table. Lives at the parent level.
- Parser productions, even simple ones. Parser work spans
  lexer → grammar → IR → eval; the consolidation pattern for that
  is the `@grammar/<topic>` anchor convention, not a single file.

## Cross-references

`*ebv-mode*` is defined in `src/types/registry.lisp` (so the XPath
baseline can read it without depending on this directory). The
SPARQL EBV extension is registered from `ebv.lisp` into the types
hook (`*ebv-extension*`). This split lets XPath consumers use EBV
without loading SPARQL, while SPARQL gets the strict semantics it
needs through the mode toggle.

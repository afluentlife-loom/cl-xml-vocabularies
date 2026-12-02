# SPARQL parser front-end

String syntax → AST. Recursive-descent grammar with a declarative
token-rewriter DSL for the cross-cutting token transformations
(e.g. `!BOUND(?x)` → `EMPTY(?x)`, `IF(a,b,c)` → XPath `if-then-else`).

## Files

| File | Role |
|---|---|
| `main.lisp` | Lexer (`tokenize-sparql`) + parser-combinator primitives (`sp-peek`, `sp-pop`, `sp-expect`) + grammar productions (SELECT, CONSTRUCT, ASK, DESCRIBE, WHERE, FILTER, OPTIONAL, GRAPH, VALUES, BIND) + IR rewrites (token → XPath text, XPath IR → SPARQL semantics, term-shadow rewrite) |
| `token-rewriter.lisp` | DSL: `define-token-rewriter` macro, rule registry, application engine |
| `token-rewriter-rules.lisp` | The actual rules (loaded AFTER `main.lisp` because rules reference helpers defined there) |

## How the pipeline goes

```
SPARQL string
    │
    ▼  tokenize-sparql
[(:keyword "SELECT") (:var "x") ...]
    │
    ▼  sp-parse-* (top-level form dispatch)
    ▼  sp-parse-group-pattern (WHERE bodies)
    ▼  sp-parse-filter / sp-parse-filter-expression
    │     │
    │     ▼  sparql-tokens->xpath-text (handles SPARQL-specific tokens)
    │     ▼  parse-xpath (delegates to the XPath module)
    │     ▼  rewrite-xpath-ir-for-sparql (=  → sparql:eq, etc.)
    │     ▼  rewrite-term-shadows-for-sparql (route vars to !term shadows)
    ▼
s-sparql AST
```

The `parse-sparql` entry point in `main.lisp` is the only public
entry from outside the parser/ tree.

## Per-grammar-production anchors

Grammar productions that span multiple files (parser + AST + eval)
carry `@grammar/<topic>` anchor comments at every site. Grep for the
anchor to recover the full site set.

Currently anchored in this directory:

| Anchor | Primary site | Spec |
|---|---|---|
| `@grammar/CONSTRUCT-WHERE-shortcut` | `main.lisp` `sp-parse-construct` | §16.2.2 |
| `@grammar/CONSTRUCT-from-datasets` | `main.lisp` `sp-parse-construct` (shares entry) | §16.2 + §13.2 |
| `@grammar/InlineData-paren-disambig` | `main.lisp` `sp-parse-values` | §5.2.3 |
| `@grammar/SubSelect-at-group-top` | `main.lisp` `sp-parse-group-pattern` | §18.2.4 |
| `@grammar/FILTER-EXISTS-in-expr-body` | `main.lisp` `*sparql-exists-slots*` | §17.4.1.5 |
| `@grammar/Aggregate-projection-validity` | `main.lisp` `sp-check-aggregate-projection` | §18.2.4.1 |

The primary site for each topic carries the canonical `SITES:` list
as a docstring header. Other sites reference back.

## Convention for parser-shaped fixes

On a fix that touches >1 file (parser + AST + eval is the common
shape):

1. **Stamp the anchor first.** Pick a topic name (noun phrase
   matching the spec section or grammar production), stamp
   `;; @grammar/<topic>` at every site you're about to touch.
2. **The first stamp carries the canonical SITES list** as a
   docstring header listing all affected sites.
3. **Subsequent sites carry shorter references** back to the
   canonical site (`@grammar/<topic> — see main.lisp:NNN`).
4. **Then make the behavioural change.**

The first step pays back on the *next* time anyone touches the same
grammar production — the full surface is one `grep` away.

## What's load-bearing here vs. just commentary

- `main.lisp` is ~2400 lines and contains discrete sub-concerns
  (lexer, combinators, query-shape grammar, group-pattern grammar,
  triples-block grammar, FILTER-expression capture + IR rewrite,
  VALUES, BIND, IRI resolution). It could be split internally; the
  decision was to defer until the next big parser change makes
  navigation pain genuine.
- `token-rewriter.lisp` is the DSL implementation. Rarely needs
  touching once the DSL is in place.
- `token-rewriter-rules.lisp` is the small, declarative file that's
  the right place to add a new cross-cutting token rewrite.

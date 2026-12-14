# Choosing a template rule

<a id="rule-index"></a>
## Rules are filed by what they can match

A pattern is matched from the node upwards, its last step first. So a rule
whose last step is a name can match only nodes of that name. When a
stylesheet's rules are first used, each is filed by its last step: by kind and
local name where the step names one, and otherwise by the kinds of node it can
match. A node is offered only the rules filed under its name and its kind, and
XSLT's rules of preference choose among those.

### Prior art

- Philip Wadler, "A formal semantics of patterns in XSLT", Markup Technologies
  1999, <https://homepages.inf.ed.ac.uk/wadler/papers/xsl-semantics/xsl-semantics.pdf>:
  matching and selecting as two readings of one pattern.
- Charles L. Forgy, "Rete: A fast algorithm for the many pattern/many object
  pattern match problem", Artificial Intelligence 19(1), 1982,
  <https://doi.org/10.1016/0004-3702(82)90020-0>: rules indexed by what their
  conditions test. This index is one level of such a network and keeps no
  state between nodes.

### Where it is

- `src/xslt/templates.lisp`: `template-table`, `pattern-dispatch-keys`, `template-candidates`
- `src/xslt/patterns.lisp`: `pattern`

### Measured

Filing the rules that have no plain name by kind of node, as well as the named
ones by name, took xsltmark's `dbonerow` to 0.709 times its instructions and
the musicxml cases to between 0.727 and 0.745 (internal record of 2026-11-30; the figures include
that plan's other repairs). No output changed.

<a id="value-index"></a>
## A value in a pattern gets an index

`match="row[id='0432']"` is asked of every row of a table, and almost always
answers no. The answer depends on the node alone, so it can be prepared. At
the sixteenth question in one document, the engine finds all the rows whose
`id` is one of the pattern's literals, and keeps one bit for each record of
the document. From then on the predicate is a bit test.

It applies to a child or attribute step with a plain name and exactly one
predicate, which must compare a child, an attribute or the node itself with
string literals by `=`, possibly joined by `or`. The table behind it is the
[hash join](joins.md#hash-join)'s, with that join's conditions.

### Prior art

Patrick Valduriez, "Join Indices", ACM Transactions on Database Systems 12(2),
1987, <https://doi.org/10.1145/22952.22955>, and, for the bits, Patrick O'Neil
and Goetz Graefe, "Multi-Table Joins Through Bitmapped Join Indices", SIGMOD
Record 24(3), 1995, <https://doi.org/10.1145/211990.212001>.

### Where it is

- `src/xslt/patterns.lisp`: `value-index-plan`, `%value-index-predicate-plan`, `%value-index-build`, `%value-indexed-match`

### Measured

xsltmark's `dbonerow`, with the index and without it in one image: 37.80 ms
against 44.19 ms, the median of eleven interleaved runs (x86-64 Linux,
internal record of 2026-12-01).

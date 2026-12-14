# Validation

<a id="particle-automaton"></a>
## A content model is an automaton that can stop and go on

A schema says which children an element may have with an expression of
sequences, choices and repetitions. The validator compiles each one once, and
matching it is a *state*: the stack of open particles with a counter for each.
A state is data. Validation can stop between two children and go on later,
which a recursive matcher cannot, and which validating a stream needs.

`maxOccurs="1000"` is a counter that goes to a thousand, not a thousand copies
of the particle.

### Prior art

- V. M. Glushkov, "The abstract theory of automata", Russian Mathematical
  Surveys 16(5), 1961, <https://doi.org/10.1070/RM1961v016n05ABEH004112>.
- Anne Brüggemann-Klein and Derick Wood, "One-Unambiguous Regular Languages",
  Information and Computation 142(2), 1998,
  <https://doi.org/10.1006/inco.1997.2695>: why the rule that XML Schema calls
  Unique Particle Attribution makes the next child decide the next state.

### Where it is

- `src/xsd/content-automaton.lisp`: `cm-program`, `cm-step`

### Measured

By its verdicts: the recursive matcher it replaced is kept, and a check
compares the two (`src/xsd/instance-validator-reference.lisp`).

<a id="schema-compiled"></a>
## A simple schema is checked over the parsed columns

A document with a schema has a vocabulary that is known before it is read. For
a schema that stays inside a closed set of features, each content model is
compiled to a deterministic table (the state and the child's name give the
next state) and the document is checked by one walk over the
[source tree](source-tree.md#columns)'s columns, with no node objects. Simple
values are read from the octets once, and the typed value is kept for whoever
asks for it.

The pass answers only when the document is valid. At a violation, or at a
feature outside the set, it gives up without a trace and the general validator
runs, so there is one author of error messages. Each reason for giving up has
a name and is counted.

### Prior art

- Margaret G. Kostoulas, Morris Matsa, Noah Mendelsohn, Eric Perkins, Abraham
  Heifets and Martha Mercaldi, "XML Screamer: an integrated approach to high
  performance XML parsing, validation and deserialization", WWW 2006,
  <https://doi.org/10.1145/1135777.1135796>.
- *Efficient XML Interchange (EXI) Format 1.0*, 2nd edition, W3C 2014, §8.5
  "Schema-informed Grammars", <https://www.w3.org/TR/exi/>.

Both build the schema into the parser. Here it is a second pass over what the
ordinary parser left.

### Where it is

- `src/xsd/schema-compiled.lisp`: `schema-compiled-validate`, `sc-program`, `sc-type`, `%sc-glushkov`, `+sc-fallback-causes+`

### Measured

Validating a music library of one repetitive vocabulary: 19,638 million
instructions before, 11,661 million after a repair to the general validator,
and 5,453 million with this pass (internal record of 2026-12-01). It helps little where its
features stop: over the W3C's XML Schema tests the saving was 2.6%
(internal record of 2026-11-30).

<a id="perfect-hash"></a>
## Not adopted: a perfect hash of the schema's names

Since a schema gives the names in advance, a hash function with no collisions
could be generated for them, and a name recognised from its octets with one
probe. It was built and measured, and it cost 2% **more** than the string
lookup it replaced. The parser's small cache already answers for a name seen
before in a few instructions, so a schema can only save the first sight of
each name. The engine keeps the parser's own interning.

### Prior art

Michael L. Fredman, János Komlós and Endre Szemerédi, "Storing a Sparse Table
with O(1) Worst Case Access Time", Journal of the ACM 31(3), 1984,
<https://doi.org/10.1145/828.1884>.

### Where it is

- `src/xsd/schema-compiled.lisp`: `sc-run-name-map`

### Measured

internal record of 2026-11-30. Interning names was 10.2% of the parse of the music library and
13.9% of that of a file of transactions, and that is all a better name table
could have saved.

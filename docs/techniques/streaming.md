# Streaming

<a id="set-state"></a>
## One pass, with a set of live states for each open element

To answer a path while a document goes by, the engine keeps, for each element
that is open, the set of places in the path that could still go on from there.
The set is a bit mask. A start tag computes the child's set from its parent's,
and an end tag drops it. Memory is bounded by the document's depth times the
path's length, however long the document is; text is kept only inside an
element that the path has selected.

### Prior art

- Yanlei Diao, Mehmet Altinel, Michael J. Franklin, Hao Zhang and Peter
  Fischer, "Path sharing and predicate evaluation for high-performance XML
  filtering", ACM Transactions on Database Systems 28(4), 2003,
  <https://doi.org/10.1145/958942.958947> (YFilter): a stack of sets of states
  of a nondeterministic automaton.
- Todd J. Green, Ashish Gupta, Gerome Miklau, Makoto Onizuka and Dan Suciu,
  "Processing XML streams with deterministic automata and stream indexes", ACM
  Transactions on Database Systems 29(4), 2004,
  <https://doi.org/10.1145/1042046.1042051>: the deterministic alternative,
  built lazily. The engine does not do this for paths.

### Where it is

- `src/xpath-stream/xpath-stream.lisp`: `compile-stream-query`, `run-stream-query`, `stream-query`, `explain-query`

### Measured

Reading a number straight from the octets that go by, where the consumer asked
for one, instead of making a string first: 2.9 ms and 0.28 MB a pass against
9.3 ms and 20.38 MB, over the corpora's 81,629 numeric texts
(`src/xpath-stream/typed-delivery.lisp`, which also says when it costs more).

<a id="posture-and-sweep"></a>
## Streamability is a type system

XSLT 3.0 §19 decides from the text of a stylesheet whether an expression can
be evaluated in one pass. It gives each expression a *posture*, where the
nodes it returns lie relative to the reading position, and a *sweep*, how far
evaluating it moves that position. Both are small ordered sets, and an
expression's values follow from its operands'. That makes it type inference,
and the engine runs it on the machinery it uses for static types.

### Prior art

- XSLT 3.0 §19, <https://www.w3.org/TR/xslt-30/#streamability>.
- Types that also say what evaluation does: David K. Gifford and John M.
  Lucassen, "Integrating functional and imperative programming", LFP 1986,
  <https://doi.org/10.1145/319838.319848>.

### Where it is

- `src/eval/stream-type.lisp`: `stream-type-of`, `posture-join`, `sweep-max`
- `src/xslt/streamability.lisp`

### Measured

By its verdicts. The W3C's suite holds 66,643 expressions with the posture and
the sweep each must have, and `test/stream-type-driver.lisp` scores every one.

<a id="doors"></a>
## What cannot stream keeps one subtree

While a stylesheet runs over a stream, an operand that consumes the input is
evaluated by one of three routes: node by node, looking at names and
attributes only, or as text. An expression that none of them handles yet is
evaluated on a copy of the subtree it is asked about. The answer is right, and
the memory is that subtree's. Each such case is counted under its reason.

### Prior art

The routes are XSLT 3.0 §19.3's operand usages
(<https://www.w3.org/TR/xslt-30/#operand-roles>).

### Where it is

- `src/xslt/streamed.lisp`: `stream-classify`, `note-stream-degrade`

### Measured

Of the 2,900 streaming cases of the XSLT 3.0 suite, 2,609 take the streamed
route and 194 still read the whole document
([status.md](../status.md), 2026-12-02). The gate lets the second number fall
and never rise. Until it is zero, `xsl:supports-streaming` answers "no".

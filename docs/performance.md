# Performance

How fast the engine runs a transform, how much memory a document takes, and
where the limits are. Every figure here was measured on the machine its table
or line names, on the date given, and is a guide to that machine, not a
promise for yours: run the same measurement on your own hardware before you
size a deployment by it. Where a measurement has not been made yet, the page
says "not yet measured" rather than estimating it.

## Run time

The benchmark is Saxonica's XT-Speedo suite (pinned in
[`data/corpora.sexp`](../data/corpora.sexp)). Each case is a stylesheet, a
source document and an expected result. A run times three ways of using the
engine:

- **Precompiled** — the stylesheet is compiled once beforehand, and the run
  times parsing the source, transforming it and serialising the result. This
  is the time a service that keeps its compiled stylesheets pays per request,
  and it is **the headline figure**. It is set beside the Rust port's parse,
  transform and serialise.
- **Cold** — the same run with the stylesheet's parse and compile included:
  what a single command-line run pays.
- **Recompile** — the stylesheet compiled again after a small edit (one
  unused variable added to one template), in a process that already holds
  the original's compile: what an edit-and-rerun cycle pays. The engine has
  no incremental compile, so this recompiles the stylesheet whole.

Times are the best of 5 runs of each case (on the x86-64 machine, the longest
case the best of 3).

| | Apple silicon Mac (18 cores, 48 GiB, macOS 27.0.1), 2026-12-03 | x86-64 Linux (Ubuntu 24.04 under WSL2, 24 cores, 15 GB), 2026-12-06 |
|---|---|---|
| cases | the 93 that this engine, the Rust port, Saxon-HE 13.0 and SaxonC-HE 12.9 all ran correctly | the 111 that this engine ran in all three ways |
| **This engine, precompiled** (headline) | not yet measured | 59,748.5 ms in all; per case, 0.756 of its cold time (geometric mean) |
| **Rust port, parse + transform + serialise** | 2,616.3 ms in all | not yet measured |
| This engine, cold (compile included) | 2,589.9 ms in all; per case, 1.229 times Saxon-HE 13.0's time (geometric mean) | 60,334.9 ms in all |
| This engine, recompile after a small edit | not yet measured | 523.4 ms in all, against 532.3 ms for the first parse and compile; per case, 0.938 of the first (geometric mean) |
| This engine's parse + transform + serialise **inside the cold run** (not the precompiled mode) | 2,170.1 ms in all; per case, 1.534 times the Rust port's same three stages (geometric mean) | — |

How to read it:

- The two columns are different machines and different case sets: compare
  down a column, not across a row.
- On the Apple silicon Mac the precompiled mode has not been run yet. The
  last row is the nearest measured figure there: the same three stages the
  port's row times, taken from inside this engine's cold runs. On the x86-64
  machine, where both were measured, the precompiled total is within 1% of
  the cold total less its compile (compiling was 0.88% of the cold time), so
  the two agree there; they are not the same measurement.
- The x86-64 totals are dominated by a few long cases (one XQuery lexer case
  takes 43 seconds); the per-case geometric means weigh every case equally.
  For the 20 cases where compiling is more than half the cold time, the
  precompiled run takes 0.338 of the cold time (geometric mean).

The README's [Performance, measured](../README.md#performance-measured)
section gives the end-to-end comparison with Saxon; the run's table is
[`data/xt-speedo-run.tsv`](../data/xt-speedo-run.tsv).

## Performance considerations

### How a document's shape sets its memory

A parsed source document keeps its input bytes and refers to them, so the
text itself costs about one byte per input byte. What grows with the markup is
the per-node record, about 90 bytes per node.

| kind of document | memory (bytes per input byte) |
|---|---:|
| mostly text | about 1.04 |
| dense small elements | about 13 |
| attribute-heavy | about 8 |
| many namespace declarations | about 4 |

Documents that declare several namespaces on every element cost about 4
bytes per input byte (4.05 at 10 MB, 4.04 at 100 MB). A quarter of that is the
namespace declarations recorded for each element that declares them;
declaring namespaces once, on the root, keeps it smaller. While parsing such a
document, memory briefly reaches 9.78 bytes per input byte at 10 MB and 4.55 at
100 MB. While parsing dense markup, memory briefly reaches 1.5 to 2.4 times the
finished tree's size for small documents, falling to about 1 at 100 MB.

These figures are from an Apple M5 Mac (48 GB), SBCL 2.6.9 with a 3,072 MB
heap, measured 2026-12-08, and are a guide, not a limit.

### What a query holds

On top of the document, a query holds what it makes:

- **Counting or testing a path** (`count`, `exists`, `empty`, `boolean`,
  `not`, a path in a predicate, `if`, `and`/`or`): about 0 bytes per node
  counted. The nodes are counted where the document stores them, without
  making a node object for each.
- **Returning nodes**: about 64 bytes per node returned.
- **`//@name`** (every attribute of one name): about 64 bytes per attribute
  returned, and nothing for the elements searched.
- **The whole document as one string** (`string(/)`): about 16 bytes per
  character for markup-dense or mixed documents, about 8 for text-only ones.

For a reference set of 17 documents of up to 100 MB, the smallest heap that
parsed every one of them and walked it whole (every node counted, every attribute counted, the whole
document taken as a string) was **2,048 MB**. What sets that floor is the
whole-document string of the densest 100 MB documents. Each figure in this
section was measured on an Apple M5 Mac with SBCL 2.6.9, 2026-12-07; it is a
reference for that machine, not a guarantee.

### Steps towards earlier siblings

> **Figures not yet measured.** The figures in this paragraph are being
> measured again; each reads *not yet measured* until the new measurement
> replaces it.

The tree links each node to its next sibling, not its previous one. A step
backwards among siblings is therefore answered by walking forward from the
first sibling. This applies to `preceding-sibling::`, `preceding::`,
`xsl:number` (which counts earlier siblings) and `fn:path`.

- With a name test (`preceding-sibling::item[1]`), the cost grows with the
  number of earlier siblings, about *not yet measured* each.
- With other node tests, and for `xsl:number`, it grows with the parent's
  whole width, about *not yet measured* per child.
- Numbering every child of a parent with 10,000 children takes about
  *not yet measured* on the reference machine, and the time grows with the square of
  the width.
- For wide documents:
  - number with `xsl:number value="position()"` inside the `xsl:for-each`
    that visits the children;
  - group with `xsl:for-each-group` rather than comparing each node with its
    predecessor;
  - prefer `following-sibling::` (a forward step costs about *not yet measured*)
    where the logic allows.

### Limits of the in-memory tree

Records up to 2^31 − 1, source up to 2 GiB, decoded text up to 2 GiB; beyond
that, stream.

A document that needs more records than that is refused with the error
`err:XPDY0130` (XPath 3.1 §2.3.1 Kinds of Errors: an implementation-dependent
limit has been exceeded), whose message names the limit and the remedy.
Streaming — a streaming parse, or `xsl:source-document` with
`streamable="yes"` — builds no tree and is not held to the record limit.

### Limits on sequences

Three limits stop a query from filling the heap rather than finishing. Each is
refused with `err:XPDY0130`, which XPath 4.0's Kinds of Errors section provides
for: "limitations may exist on the maximum numbers or sizes of various
objects. An error must be raised if such a limitation is exceeded".

- **A range of more than 10,000,000 items** (`1 to 100000000`), wherever the
  range must be held whole as a list.
- **More than 1,000,000 items from one `fn:generate`** when its whole result is
  asked for.
- **More than 268,435,456 bytes (256 MiB) held by the items of one
  `fn:generate`**, estimated from each item's structure as it is delivered;
  the estimate errs high, so a call is refused early, never late.

Each limit is a parameter of the engine (`*materialize-limit*`,
`+generate-item-limit+`, `+generate-byte-limit+`). The W3C cases that
expect these sequences to be processed whole (QT4 `fold-left-022` and
`-023`, `fold-right-022` and `-023`, `drop-while-014`, six `generate-`
cases) are counted as passing with this error, since the specification
allows it.

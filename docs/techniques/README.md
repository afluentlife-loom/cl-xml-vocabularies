# The techniques the engine rests on

Each page describes one technique: what it is, whose idea it was, where the
code does it, and the measurement that shows it is worth having. They explain
the code's reasons; the W3C specifications say what the answers must be, and
nothing here changes an answer.

| page | in one line |
|---|---|
| [source-tree.md](source-tree.md) | a parsed document is columns of numbers over its own octets, and a node is a record number |
| [streaming.md](streaming.md) | one pass with a set of live path states per open element, and a type system that says when that is enough |
| [joins.md](joins.md) | a comparison inside a path is run as a hash join or a sorted join when that cannot change the answer |
| [template-rules.md](template-rules.md) | template rules are filed by what they can match, and a value in a pattern gets an index |
| [validation.md](validation.md) | a schema's content models are automata, and a simple schema is checked over the parsed columns |

This is a first set, not every technique in the engine. The regular-expression
engine is `heddle`, a library of its own with its own documentation.

## How to read a page

Every section has a stable id, written above its heading, so a comment or an
issue can name it: `docs/techniques/joins.md#hash-join`. An id is never
reused or renamed; a section that is replaced keeps its id and says what
replaced it.

The code cites a section the way it cites a specification: the page as a
document key, `doc-` and the page's name, the section by its id, and the
heading quoted after it, so `spec:doc-joins#hash-join` followed by the
heading in curly quotes. The gate checks each such citation as it checks
one of a W3C specification — the id is on the page and the heading is
under it — against the page's XML form, `data/doc-copies/joins.xhtml`,
which `tools/doc-copies.lisp` renders from the page and the gate holds to
it. A citation's public link is the page in the published tree at its
release tag.

- **Prior art** names the source by author, year and a permanent address.
  Listing it means the technique is of that kind, not that the authors'
  design was copied.
- **Where it is** names files and the definitions in them. The gate's
  `release-scorecard` suite fails when one no longer exists.
- **Measured** gives the number and the process record that measured it
  (`internal record of 2026-11-30`; the records are not published). "Instructions" are
  instructions retired. XT-Speedo is Saxonica's benchmark, and xsltmark and
  XMark are families of cases within it.

## Where Saxon's technique was an input

No Saxon source is copied here, and whoever writes engine code does not read
it. In November 2026 a separate reader, an agent session that wrote no engine
code, read the published source of Saxon-HE 13 and described in ordinary terms
which general techniques it uses. The description was checked against the
source for copied names and comments and approved before any implementer saw
it. It is not published.

Sections of it were then given to the work they concerned. This is every piece
of work whose record says it was given any. *Given* means it was allowed to
read those sections; the last column says what the record says came of it.

| work | sections given | on what | what its record says |
|---|---|---|---|
| internal record of 2026-11-30 | joins, sorting, the identity copy | joins ([joins.md](joins.md)), sorting, and copying a document unchanged | all three were design inputs |
| internal record of 2026-11-30 | copies made per node, the identity copy, clearing memory, the parse | the cost per node, compiling and serialising | the first is the shape of one repair (one copy a step, not one an item); the second, of the serialiser's table of characters to escape |
| internal record of 2026-12-01 | the parse | the cost of a parse | each technique the section names, the engine already had |
| internal record of 2026-12-01 | the parse | the cost of a parse, second round | nothing said to come from it |
| internal record of 2026-12-01 | the four internal record of 2026-11-30 was given | the transform | none of it was read |
| internal record of 2026-12-01, internal record of 2026-12-02, internal record of 2026-12-02, internal record of 2026-12-02 | the same four | the transform, second to fifth rounds ([template-rules.md](template-rules.md) has part of internal record of 2026-12-01) | none of it was needed |
| internal record of 2026-12-02 | the same four | XPath compiled to closures | none of it was needed |
| internal record of 2026-11-30 | joins, positional access, the choice of a template rule | the Rust port, not this engine | its joins follow the section on joins, with the database literature |

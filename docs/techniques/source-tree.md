# The source tree

<a id="columns"></a>
## A document is columns over its octets

The reader goes over a document's octets once and makes no node objects. Each
node becomes a record: one entry in each of a few vectors of small integers
(its kind, its parent, its next sibling, its first child) and, for its names
and its content, an offset and a length into the octets that were read. Names
and clean text are never copied. Text that holds an entity reference, a CDATA
section or a carriage return is decoded while scanning into a side buffer, and
the record points there instead.

A node is then a document and a record number. Records are in document order,
so order is a comparison of integers, and an element's descendants are a
contiguous range of records.

The engine calls this the *scaffold*. It is for documents that are read; the
trees a transform builds use another structure.

### Prior art

- VTD-XML (XimpleWare), <https://vtd-xml.sourceforge.io/>: "non-extractive"
  parsing, which records where each token is and leaves the text in place.
- George P. Copeland and Setrag N. Khoshafian, "A decomposition storage
  model", SIGMOD 1985, <https://doi.org/10.1145/318898.318923>: storing a
  table by its columns.
- Torsten Grust, "Accelerating XPath location steps", SIGMOD 2002,
  <https://doi.org/10.1145/564691.564705>: an axis as a range of document-order
  numbers.

### Where it is

- `src/dom/scaffold.lisp`: `scaffold-parse`, `scaffold-scan`, `scaffold-document`, `slice-node`

### Measured

Over 89 XT-Speedo cases the parse stage takes 0.869 times Saxon-HE 13.0's
time, as a geometric mean (internal record of 2026-12-01). It was 1.202 times before the last two
rounds of work on it (internal record of 2026-12-01).

<a id="octet-names"></a>
## A name test compares without making strings

Each distinct name in a document is interned once, as the Lisp symbol that
stands for its namespace and local part, and each record keeps its symbol. A
step such as `child::w:p` is a walk down the sibling column with a pointer
comparison at each record, and `//w:p` is one pass over a range of records. A
node object is made only for a node that matches.

### Prior art

Interning names is older than XML. Scanning a range for a descendant step is
the idea of Torsten Grust, Maurice van Keulen and Jens Teubner, "Staircase
Join: Teach a Relational DBMS to Watch its (Axis) Steps", VLDB 2003,
<https://www.vldb.org/conf/2003/papers/S16P03.pdf>.

### Where it is

- `src/dom/scaffold.lisp`: `scaffold-intern-names`, `slice-matching-children`, `slice-matching-descendants`, `slice-matching-attributes`

### Measured

Counting the paragraphs of a word-processing document, `count(//w:p)`, went
from 17.6 ms to 0.6 ms
([scaffold-parser-architecture.md](../scaffold-parser-architecture.md)).

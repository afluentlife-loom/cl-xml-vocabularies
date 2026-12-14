# Joins

In `//person[@id = $sales/buyer/@person]`, each person is compared with each
buyer. Written plainly that is one loop inside another. A database would call
it a join and would not run it that way, and neither does the engine when it
can tell that the answer, and any error, will be the same.

<a id="hoisting"></a>
## One side is evaluated once

A comparison in a predicate often has a side that does not read the current
item. It is evaluated once for the step and turned into atomic values once.
The second half is what mattered: the side was already evaluated once, but as
nodes, and their values were read again for every candidate.

### Prior art

Loop-invariant code motion, a standard compiler optimisation: Alfred V. Aho,
Monica S. Lam, Ravi Sethi and Jeffrey D. Ullman, *Compilers: Principles,
Techniques, and Tools*, 2nd edition, 2006, chapter 9.

### Where it is

- `src/eval/eval.lisp`: `hoist-invariant-subexpressions`, `hoist-step-predicates`, `%hoisted-operand-atoms`

### Measured

With one repair to how an unvalidated attribute's value is read, this took 62%
of the instructions off XMark's q8 and q9 before any join was built
(internal record of 2026-11-30).

<a id="hash-join"></a>
## Equality: a hash join

For `=` on strings, the candidates' key values are put in a hash table, each
with the positions of the candidates that have it, and the other side's values
are looked up. The table is built when a filter is evaluated for the second
time over the same candidates, and is kept with the document.

The table is used only when all of these hold, and otherwise the pairs are
compared one by one:

- the comparison is the step's first predicate, and the key is a plain path
  from the candidate: child, attribute and self steps with no predicate;
- every value on both sides is a string or untyped, and the default collation
  compares by code point;
- there are at least 16 candidates, in a document that was parsed and so
  cannot change; and
- no quota is counting the evaluation's steps.

No index raises an error. If building one meets an error, the index is given
up and the loop raises the error where it always did.

### Prior art

David J. DeWitt, Randy H. Katz, Frank Olken, Leonard D. Shapiro, Michael
Stonebraker and David Wood, "Implementation techniques for main memory
database systems", SIGMOD 1984, <https://doi.org/10.1145/602259.602261>; the
survey is Goetz Graefe, "Query evaluation techniques for large databases", ACM
Computing Surveys 25(2), 1993, <https://doi.org/10.1145/152610.152611>.

### Where it is

- `src/eval/eval.lisp`: `%join-build`, `%join-selection`, `%hash-join-probe`, `%join-equality-plan`, `*join-index-memo*`

### Measured

Transform instructions over a 4 MB source, with the whole of this page in
force (internal record of 2026-11-30): XMark q8 98.9% fewer, q9 98.4% fewer. No output changed.

<a id="sorted-join"></a>
## Order: a sorted side

For `<`, `<=`, `>` and `>=` on numbers, each candidate is represented by its
least or greatest key. The candidates are sorted by it, and each value of the
other side is placed by binary search: every candidate on one side of that
point matches. All the numbers must be integers, or all doubles, and a NaN is
never chosen.

### Prior art

Mike W. Blasgen and Kapali P. Eswaran, "Storage and access in relational data
bases", IBM Systems Journal 16(4), 1977, <https://doi.org/10.1147/sj.164.0363>.

### Where it is

- `src/eval/eval.lisp`: `%range-join-build`, `%range-join-selection`, `%range-join-plan`, `%range-join-bound`

### Measured

As above: XMark q11 91.6% fewer instructions, q12 92.4% fewer (internal record of 2026-11-30).

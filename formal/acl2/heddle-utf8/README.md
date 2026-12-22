<!-- made: ai-drafted -->
# heddle's UTF-8 decoding in ACL2

**The claim: proved for the model, heddle tested against it.**

The model is a transliteration of heddle's UTF-8 functions (heddle at
c40efc8) into ACL2. The theorems below are proved of the model, against
definitions written from the Unicode Standard 18.0, chapter 3 (the tracked
copy, `specs/unicode-18-ch03.xml`). heddle itself is not proved. Its real
functions, loaded into SBCL from its source, are run against the model on
the buffers listed under "Tested", and they agree on every value.

## Re-running

```sh
ACL2_DIR=/path/to/acl2 formal/acl2/heddle-utf8/run.sh [OUT-DIR]
```

`ACL2_DIR` holds `saved_acl2` (ACL2 8.7 on SBCL 2.6.9 was used) and
`books/`. The steps:

1. `certify.sh` certifies the books from scratch with `books/build/cert.pl`.
2. It then requires three planted wrong theorems to be rejected at their
   theorem.
3. The run generates the corpus and computes every value twice: the model
   in ACL2, from the certified books, and heddle in SBCL. Both write
   per-chunk fingerprints.
4. It compares the fingerprints.
5. It checks that the comparison catches a planted fault.
6. If any chunk differs, it writes every buffer of that chunk, with every
   value from both sides, to `OUT-DIR/disagreements.txt`.

Exit status: 0 when heddle and the model agree, 1 on a certification or
harness failure, 2 on any disagreement.

Environment variables:

- `HEDDLE_DIR` (default `~/quicklisp/local-projects/heddle`): the heddle
  source that is loaded. It is read, never changed.
- `CORPUS_SEED` (default 7919) and `CORPUS_RANDOM` (default 100000): the
  random corpus.
- `JOBS` (default 4): how many processes run at once.
- `SKIP_CERTIFY=1`: reuse existing certificates.
- `FAMILIES`: limit the run to some families (default
  `x1 x2 x3 x4 w4 b4 r4 edge rand`).

Certification writes `.cert` and related files next to the books;
`.gitignore` keeps them out of the repository.

## The books

| book | what it holds |
|---|---|
| `spec.lisp` | The specification. Table 3-7's nine rows as data (D92). Table 3-6's scalar value, computed with arithmetic. D93a (unconvertible offset), D93b (maximal subpart), and 3.9.6's conversion: one scalar per well-formed character, one U+FFFD per maximal subpart. |
| `model.lisp` | heddle, transliterated: `%UTF8-DECODE` (with `%DECODED-CHAR`), `%UTF8-OCTET-AFTER`, `%UTF8-CHAR-COUNT`, `%UTF8-STRING`, `%DECODE-UTF8-INTO`, `%DECODE-UTF8-OCTETS` and `%UTF8-CHAR-BEFORE`. A character is its code point. Guards are verified. |
| `table.lisp` | D93a and D93b, worked down to Table 3-7's rows. |
| `forward.lisp` | One decoding step is the specification's (H1). The forward reading is the conversion. |
| `readings.lisp` | heddle's three whole-range readings are the conversion (H1). |
| `roundtrip.lisp` | The round trip over every scalar value (H2). |
| `twodoor.lisp` | The two-door property (H3). |
| `count.lisp` | `%UTF8-CHAR-COUNT` and `%UTF8-OCTET-AFTER` are inverse on boundaries (H4). |
| `planted/` | Three false theorems that must fail to certify. |
| `differential/` | The harness: `model-run.lsp` (ACL2), `heddle-driver.lisp` (SBCL), `gen-corpus.lisp`, `run-job.sh`. |

## Proved (for the model)

### H1: one step, and whole ranges

**`DECODE-STEP-SPEC`**: `(utf8-decode buf i end)` equals
`(spec-step (bytes-from buf i end))` for every octet buffer and every
`i < end <= (len buf)`. `spec-step` is written from the specification, not
from the decoder:

- When a row of Table 3-7 matches at the offset, the step gives Table 3-6's
  scalar value and the row's length.
- Otherwise the offset is unconvertible (D93a). The step gives U+FFFD and
  the length of the maximal subpart (D93b).

`maximal-subpart-len` is `max(1, longest prefix that is a prefix of some
row)`. It is stated by the definition and worked down to the rows in
`table.lisp`.

**`UTF8-READING-IS-CONVERT`**: the forward walk from `i` to `end` is
`(convert (bytes-from buf i end))`, which is 3.9.6's conversion.

**`UTF8-STRING-SPEC`, `DECODE-UTF8-INTO-SPEC` and
`DECODE-UTF8-OCTETS-SPEC`**: each of heddle's whole-range readings, including
its ASCII fast path, gives the conversion's characters.

**`WF-CHAR-SCALAR`**: every row decodes to a scalar value. This means
`%DECODED-CHAR`'s fallback to U+FFFD is never reached from the decoder.

### H2: the round trip

**`ENCODE-SCALAR-WELL-FORMED`** and **`ROUNDTRIP`**: for every scalar value
`v`, Table 3-6's encoding of `v` is a row of Table 3-7, and the model
decodes it to `v` with its length as the width. The scalar values are 0 to
10FFFF, with the surrogates (U+D800–U+DFFF) excluded: 1,112,064 values.

The proof is by exhaustion inside the logic. A ground check over all
1,114,112 code points takes 0.3 s, and `ROUNDTRIP-CHECK-IMPLIES`
generalises that check into the theorem. `planted/wrong-surrogate-roundtrip`
claims the same with the surrogates included, and it is rejected.

### H3: the two doors agree

**`TWO-DOORS`** concerns a place `i` that the forward reading from `floor`
stops at (`boundaryp`). Let `p` be the start of the forward unit that ends
at `i`. Then `%UTF8-CHAR-BEFORE` at `i`:

- answers that unit's character and `p` when the unit's octets are a row of
  Table 3-7;
- answers NIL when they are not. The forward unit is then a U+FFFD for a
  maximal subpart.

It never answers anything else. **The two doors never disagree.** On
ill-formed input the reverse door abstains by design, and the forward door
gives the replacement. `planted/wrong-reverse-answers` claims that the
reverse door always answers, and it is rejected.

Three more theorems hold without assuming that `i` is a boundary:

- **`CHAR-BEFORE-SOUND`**: wherever the reverse reader answers `(code, j)`,
  `j` is a forward boundary from `floor`, `[j, i)` is a row, and the forward
  step from `j` reads `code` and lands on `i`.
- **`CHAR-BEFORE-OF-ROW`** (completeness): a row that ends at `i` and
  starts at or above `floor` is always answered.
- **`NON-CONTINUATION-IS-BOUNDARY`**: every octet outside 80 to BF begins a
  forward unit, whatever ill-formed octets stand around it.

### H4: count and octet-after

- **`OCTET-AFTER-OF-COUNT`**: at a boundary `from`,
  `(octet-after (count from)) = from`.
- **`COUNT-OF-OCTET-AFTER`**: for `n` at most the number of characters,
  `(count (octet-after n)) = n`.
- **`OCTET-AFTER-OF-COUNT-ROUNDS-UP`**: off a boundary, `octet-after` of the
  count is the first boundary at or past `from`.

### What the model is, and is not

The model is a literal transliteration that uses lists and `nth`, read
against heddle's source. It is not generated from heddle.

- `%UTF8-DECODE`'s three callers that differ only in how an octet is read
  (`%UTF8-CHAR-AT`, `%UTF8-CHAR-AT*`, and the generic loops) are one
  function in the model.
- On SBCL, `%DECODED-CHAR` reduces to its range test, and the model keeps
  only that test.
- Fixnum declarations are not modelled. Every index in the theorems is a
  natural number no larger than the buffer's length.

The differential below is the check that the transliteration is faithful.

## Tested (heddle against the model)

Each buffer goes through these operations, in the same order on both sides.
The full contract is in `differential/model-run.lsp`:

- **A**: `%UTF8-CHAR-AT` (simple octet vector) and `%UTF8-CHAR-AT*`
  (adjustable vector) at every offset `i`, with `END` at every place up to
  four octets past `i` and at the buffer's end. This covers sequences
  truncated by `END`.
- **B**: `%UTF8-STRING`, `%DECODE-UTF8-INTO` (on an adjustable vector, so
  its generic loop) and `%DECODE-UTF8-OCTETS` over the whole buffer.
- **C**: `%UTF8-CHAR-BEFORE` at every place, with `FLOOR` 0 and every floor
  up to four octets below.
- **D**: `%UTF8-CHAR-COUNT` from starts 0 and 1 to every place, and
  `%UTF8-OCTET-AFTER` for every count up to one past the total.

The families, and how far each is exhaustive:

| family | buffers | exhaustive? | operations |
|---|---|---|---|
| X1 | all 256 one-octet buffers | yes | A–D |
| X2 | all 65,536 two-octet buffers | yes | A–D |
| X3 | all 16,777,216 three-octet buffers | yes | A–D |
| X4 | all 4,294,967,296 four-octet buffers | yes, for two operations | `%UTF8-CHAR-AT` at 0 with END 4, and `%UTF8-CHAR-BEFORE` at 4 with FLOOR 0 |
| W4 | F0–F4 followed by three continuations (1,310,720): every candidate 4-octet character, including above 10FFFF (F4 90+) | yes | A–D |
| B4 | 26 boundary octets, every 4-octet combination (456,976) | yes, over the boundary set | A–D |
| R4 | any first octet followed by three boundary octets (4,499,456) | yes, over that set | A–D |
| EDGE | 3,574 buffers: every edge scalar value, whole and truncated at each length; overlongs; surrogates; values above 10FFFF; F5–FF; lone continuations; Tables 3-8 to 3-11; each in eight contexts, such as between `a` and `b`, doubled, or next to 2- and 4-octet characters; all 2,048 surrogates and the edges of the planes past 10FFFF between `a` and `b` | — | A–D |
| RAND | 100,000 seeded random buffers (seed 7919, 0 to 24 octets) of mixed well-formed and ill-formed pieces | — | A–D |

The boundary set is 00 41 7F 80 81 8F 90 9F A0 BF C0 C1 C2 DF E0 E1 EC ED EE
EF F0 F1 F3 F4 F5 FF: each edge Table 3-7 draws, and ASCII.

The full operations A–D are not run on all 4-octet buffers. That is about
94 values a buffer, roughly 400 billion values, some twenty times this
whole run. X4 instead runs the two
operations that see a whole 4-octet sequence, once in each direction. W4,
B4 and R4 run the full operations over the 4-octet buffers where the rows
of Table 3-7 differ.

**Result: heddle and the model agree on every value**: 18,851,841,705
values in 66,759 chunks.

| family | chunks | values |
|---|---:|---:|
| X1 | 1 | 4,352 |
| X2 | 256 | 2,543,360 |
| X3 | 256 | 1,066,205,184 |
| X4 | 65,536 | 17,179,869,184 |
| W4 | 320 | 111,935,488 |
| B4 | 26 | 42,654,396 |
| R4 | 256 | 421,257,576 |
| EDGE | 8 | 490,372 |
| RAND | 100 | 26,881,793 |

Each value is compared, not only each buffer. A value is a code, a width, a
count, a start or NIL. The two sides each keep two running hashes per chunk
(modulo 2^31−1) and a count of values. If any chunk's line differs, both
sides write that chunk again value by value, and `diff` of the two is the
disagreement, verbatim.

Before reporting agreement, the run plants a wrong decoder in the driver
(never in heddle): one that gives every U+FFFD a width of one octet. The run
then requires the comparison to report it. The plant is seen in
21 of X2's 256 chunks.

## Cost

One run of `run.sh` (JOBS=6, Apple silicon, on a host shared with other
work) took 5 min 34 s of wall time:

- **Certification from scratch: 120 s.** It produced 160 theorems:

  | book | theorems |
  |---|---:|
  | spec | 8 |
  | model | 8 |
  | table | 30 |
  | forward | 35 |
  | readings | 11 |
  | roundtrip | 13 |
  | twodoor | 43 |
  | count | 12 |

  The three planted books are rejected in about a second.
- **The differential: 213 s.** It ran 172 jobs, ACL2 and SBCL. The
  2 × 64 jobs of X4 dominate.

Building it took about three hours of one session, most of it on the
two-door property. That part needed a notion of a forward boundary
(`boundaryp`), the unit before a place (`unit-before`), and the lemma that
every non-continuation octet is a boundary.

A memory fault deserves a note. Twice during development, SBCL faulted
inside ACL2's linear arithmetic (`NEW-VARS-IN-POT-LST`), reproducibly, at
the same address. Both times the trigger was a `:linear` rule with trigger
terms (`utf8-width-bounds`), during the admission of a walk over the
decoder. Replacing it with plain `:linear` corollaries, and admitting the
walks in a minimal theory, avoided the fault. The committed books do not
reach it.

# Citing sources: quote, or cite, describe and caution

<!-- audience: contributor -->
<!-- type: reference -->
<!-- made: ai-drafted -->

How this repository's code refers to the specifications and standards it implements. A
source whose terms permit quotation is quoted verbatim, and the quotation is checked. A
source whose terms forbid publishing its text is cited, described in our own words and
cautioned. Its words are kept, and checked, only in the private development tree.

## Which rule applies

Each tracked source's terms are read once and recorded. `tools/spec-licence-check.lisp`
holds the tracked terms in its `*TERMS*` table:

- **A source whose terms permit quotation.** Published code may quote it, naming the source and
  the section. This covers the W3C Recommendations and drafts, the EXPath modules (whose W3C
  Community agreements ask for an attribution naming the specification and its version), the
  IETF RFCs and the OASIS specifications.
- **A source whose terms keep it private.** Its `*TERMS*` row is marked PRIVATE-ONLY, and
  published code must not carry its text. Today that is the Unicode Standard and the Unicode
  Terms of Use page: the Terms forbid incorporating Unicode material "in whole or in part"
  into a publication without Unicode's written permission. The UTS #10 collation report is
  under the same terms. It is cited by section number only.

Unicode's own data files, CLDR and the UCD, are published under a different licence, the
Unicode License V3. That licence permits redistribution with its notice, so they are not
affected.

## Quoting a source that permits it

Write a fragment citation with the quotation in curly quotation marks: the citation prefix,
the source key, `#`, the fragment id, and then the quoted words. The quotation must be the
source's own words, exactly as they appear. The `spec-links` label finds every such citation
in `src/`, `tools/`, `test/` and `docs/`. It verifies the words against the tracked copy, and
records a durable key and a public link for each in `data/spec-links.sexp`.

## Citing a source that keeps its text private

At the place in the code, write three things, and nothing of the source's own wording.

1. **Cite.** Use the source's own recommended citation format where it publishes one. Add the
   portion (chapter, section, definition, table) with its fragment citation, and a link to
   that portion. For the Unicode Standard, Unicode's format is:

   > The Unicode Consortium. The Unicode Standard, Version 18.0.0, (South San Francisco: The
   > Unicode Consortium, 2026. ISBN 978-1-936213-36-8)
   > https://www.unicode.org/versions/Unicode18.0.0/

   followed by, for example, "chapter 3: 3.9.6, definition D93b" and
   `https://www.unicode.org/versions/Unicode18.0.0/core-spec/chapter-3/#G66453`.

   Where a source publishes no format, use the ISO 690 form for an online document and say so:
   AUTHOR. *Title* [online]. Available from: URL [viewed DATE].
2. **Describe.** State the rule in our own words: what the code does and why. Do not
   paraphrase sentence by sentence or rearrange the source's sentences. If the description
   would not make sense to someone who had never read the source's wording, it is a
   description.
3. **Caution.** Put this fixed sentence beside the description:

   > CAUTION. This description is ours, not the source's text: to understand, check or improve
   > this code, read the cited source itself.

Write the section numbers without a `§` sign unless the source's name comes right before them.
The citation lint otherwise reads a bare `§3.9.6` as a section of the directory's default
specification.

**The source's words are kept privately and still checked.** Add them under
`docs/restricted-quotations/`, which `tools/public-snapshot.sh` never publishes. Put them in a
Markdown file per source, under a `## PATH` heading that names the code file. Write them as
the fragment citations with quotations described above.

- `spec-links` verifies them exactly as it verifies any quotation. Their rows go to
  `docs/restricted-quotations/spec-links.sexp`, not the published table.
- It also holds both directions:
  - each kept quotation must name a code file that cites the same fragment;
  - each citation of a PRIVATE-ONLY source in a published file must have a kept quotation.
- A check's own phrases, such as the licence check's clauses and notices, go in
  `docs/restricted-quotations/spec-licence.sexp`. The check names each one as `(:held NAME)`.

**Short fragments.** A test that finds a passage may name a few of its words: a heading, a
table title, or a phrase of fewer than ten words. This is allowed only to locate the passage,
never to state the rule.

## The guard

The `spec-licence` label refuses, in any file the published snapshot would carry, ten
consecutive words from one sentence of a PRIVATE-ONLY source's tracked copy. A refusal names
the file, the line and a hash of the source sentence. Some text is set aside, each item with
its reason, in `*RESTRICTED-TEXT-ALLOWED*`:

- licence wording that a tracked source permitting publication also uses;
- the source's own recommended citation;
- paths published under another licence that permits it (`data/cldr/`);
- a notice kept on purpose, held by the hash of the sentence it repeats and never by its words.
  A hash no repeat uses is refused too.

Ten words is the width because the shortest quotation the tree held was ten words long. Eight
words also caught ordinary English, and twelve missed real quotations.

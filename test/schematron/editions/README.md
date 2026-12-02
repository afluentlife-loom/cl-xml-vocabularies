# ISO Schematron schemas, three editions

The RELAX NG compact schemas of three ISO Schematron editions, copied
verbatim with their ISO/IEC permission notices (each directory's `LICENSE`,
and the header of each `.rnc`), which permit copying and distribution
provided the notice is included:

| dir    | source | commit |
|--------|--------|--------|
| `2016` | `https://github.com/schematron/schema-2016` ("Unofficial copy of schema(s) for ISO Schematron 2016") | `c785b593daf8b33ebd1bf7a942dd6ecd4c2d7bfd` (2018-02-10) |
| `2020` | `https://github.com/Schematron/schema` | `655a641` (2021-08-16) — the "2020 schemas" commit `755d9af` plus its one fix: that commit declares the default namespace as the Schematron URI written twice |
| `2025` | `https://github.com/Schematron/schema`, branch `2025-edition` | `f12483d056f97feac7630dea1949449d72741271` (2025-04-01, "changes to reflect DIS comments") |

Retrieved 2026-09-30. `../editions.lisp` reads them with this engine's RELAX
NG compact reader, computes each element's simplified content model, and
checks that `src/schematron/deltas.xml` claims every element that changed
between consecutive editions — the gate suite `schematron-edition-deltas`.

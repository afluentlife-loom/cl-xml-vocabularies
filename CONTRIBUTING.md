# Contributing to cl-xml-vocabularies

**Issues are welcome.** A bug report is most useful with a minimal
failing case: the stylesheet or query, the input, the expected and the
actual output, and your SBCL version and platform. A disagreement with a
W3C specification is welcome too: name the section.

**Pull requests are not accepted for now.** Every change here goes through
a gate and a written record that an outside patch cannot easily join yet;
a failing case in an issue is the most effective way to get something
fixed.

Also settled:

- The licence is MIT (`LICENSE`); a contribution would be under it.
- Security problems are not reported in public: see `SECURITY.md`.
- Published pages follow
  [the writing standard](docs/contributing/writing-standard.md).

## The clean room

Code here is written from the W3C specifications, the published literature
([`docs/techniques/`](docs/techniques/README.md)) and this project's own
sources and measurements, and never from Saxon's source. Running Saxon and
comparing its output with this engine's is allowed. So a change must not be
written with Saxon's source open, or from memory of it: if you have read the
part of Saxon that does what you would change, leave that part to someone
else. The README's [Background](README.md#background) says how Saxon's source
was read for this project once, and by whom.

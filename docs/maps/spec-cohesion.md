# Map: spec-cohesion — the citation extractor and corpus

The scanner that reads every § in the tree should itself be readable:
every definer documented, with an opening contract sentence, and no
backticked name in its docstrings pointing at nothing. Citations are
not required here — this is tooling, not an implementation of a
specification — except where an entry says so.

Requires: docstring, contract, refs-resolve
Gap ceiling: 0

## Extraction
- file: src/spec-cohesion/extract.lisp

## Corpus and resolution
- file: src/spec-cohesion/corpus.lisp
- `cl-xml-vocabularies/spec-cohesion:edge-spec-key` — requires: parameters

## Query and emit
- file: src/spec-cohesion/query.lisp
- file: src/spec-cohesion/emit.lisp

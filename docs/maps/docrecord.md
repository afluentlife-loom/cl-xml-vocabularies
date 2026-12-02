# Map: docrecord — the docstring record system documents itself

A map references records and says what they must carry. This one
covers its own system, so the tool is its own first subject: every
definer in the four files needs a docstring with an opening contract
sentence, every backticked name in those docstrings must resolve, and
every parameter must be named in the text.

Requires: docstring, contract, refs-resolve, parameters
Gap ceiling: 0

## The reader
- file: src/docrecord/package.lisp
- file: src/docrecord/grammar.lisp
- file: src/docrecord/index.lisp

## The writer and the maps
- file: src/docrecord/writer.lisp
- file: src/docrecord/maps.lisp

# RELAX NG test suite

`spectest.xml` is James Clark's RELAX NG test suite, retrieved 2026-09-30 from
`https://raw.githubusercontent.com/relaxng/jing-trang/master/mod/rng-validate/test/spectest.xml`
(135,466 bytes, sha256 `3812289f941d4a1a…`). It is distributed under the BSD
licence in `COPYING.jing-trang` (Copyright (c) 2001-2003 Thai Open Source
Software Center Ltd), which must accompany it.

`driver.lisp` runs it against `cl-xml-vocabularies/relaxng`: the gate suite
`relaxng-spectest`.

`compacttest.xml` is jing-trang's compact-syntax test suite, retrieved
2026-09-30 from
`https://raw.githubusercontent.com/relaxng/jing-trang/master/mod/rng-schema/test/compacttest.xml`
(55,412 bytes, sha256 `3d541771…`), under the same licence.
`compact-driver.lisp` (loaded after `driver.lisp`) runs it: the gate suite
`relaxng-compacttest`.

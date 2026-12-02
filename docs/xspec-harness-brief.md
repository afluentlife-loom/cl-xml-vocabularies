# Brief: XSpec Harness — the protocol's independent test format, for BOTH engines, with Saxon as executable oracle

**For the three sessions after this one. Deliverables: this brief +
`docs/xspec-harness-spec.md` (session A, done together — the
function-space precedent), a FIXTURE SUITE + GOLDEN REPORTS (session
B, independent of A), a REVIEW (session C), then the build (D).**
Written 2026-08-21 by session A; rescoped the same day on David's
correction — the first cut lived in the Swift repo and was scoped
Swift-only; **the harness serves both engines**. David's originating
brief, verbatim: *"added xspec to test - opportunity for independent
test harness. spec."* Every factual claim below carries its
re-verification; re-verify rather than trust (prediction ledger: 0/8
from recollection, 5/5 from measurement).

**Path convention, both docs:** `Sources/…`, `Tests/…`,
`Benchmarks/…` are in `swift-xml-vocabularies/`; `src/…`, `test/…`,
`tools/…`, `docs/…` are in this (parent, CL) repo.

---

## 0. The opportunity, in one paragraph

The three-role protocol's session B writes tests the spec's author
never saw — but they are still tests in our own harnesses against
our own engines, verified only by B's reading of the spec. XSpec
(<https://github.com/xspec/xspec>, now cloned at `test/xspec`) is
the XSLT world's unit-test format: engine-neutral `.xspec` XML
documents, plus a reference implementation (itself pure XSLT 3.0)
that runs them under Saxon. A `.xspec` fixture authored by B runs
under Saxon at authoring time — so the EXPECTATIONS are validated by
an independent, mature engine before either of ours sees them — and
then runs against BOTH our engines forever after: one corpus, one
golden set, three implementations judging the same artifact.
Independence stops being procedural (a fresh session) and becomes
constructed. The same clone is also a conformance corpus: XSpec's
own compiler is a 50-file real-world XSLT 3.0 program, and "our
engine runs XSpec" is a milestone with a name people outside this
repo understand.

## 1. Read first

- `../CLAUDE.md` — operational rules.
- `docs/xspec-harness-spec.md` — the spec this brief fronts.
- `swift-xml-vocabularies/docs/function-space-brief.md` §1–§2 — the
  protocol and roles table this arc reuses; the independence
  rationale in its §2 is the thing XSpec upgrades.
- `test/xspec/tutorial/escape-for-regex.xspec` — a complete real
  `.xspec`, one deliberately failing scenario included; the spec's
  v1 subset was drawn to cover it.
- `test/qt3-driver.lisp` — the precedent for a native CL driver
  reading a foreign test-catalog format; the CL runner is its
  sibling.
- narrative: `xspec-harness-spec-2026-08` (this arc);
  `initial-match-selection-2026-08` (the §2.3.1 lesson the Swift
  invocation API must inherit — CL already paid for and fixed it);
  `function-space-tests-2026-08` (the golden-transcript precedent
  B's golden reports follow).

## 2. Session protocol (every role)

1. `(authority:check-intent …)` via `lisp-eval` before starting; if
   it redirects to open a narrative entry, do that (it did for A).
2. New narrative entry per role (`xspec-harness-tests-2026-08`,
   `-review-`, `-impl-`), added to `narrative/map.md`, updated
   concurrently, false starts included.
3. Image over shell for CL-side and XML-side questions — the bash
   smell-gate WILL fire on grep over namespaced XML; it did on A.
   DOM-walk via `fxml:parse` + `fxml.rune-dom:make-dom-builder`
   (note: NOT `fxml.dom:make-dom-builder`, and do not mix
   `cxml:parse-file` with `fxml.dom` accessors — the type mismatch
   is silent inside a handler-case).
4. `swift test` stays green (pending-skip idiom for unbuilt
   behaviour). The CL gate
   (`tools/verify-everything.lisp --dynamic-space-size 3072`) is
   owed by any session that touches CL code — D does (the driver).

## 3. Roles

| role | reads | produces | must NOT |
|---|---|---|---|
| **A — spec** (done) | the clone, both codebases, live measurements | this brief; the spec | tests; implementation |
| **B — fixtures + goldens** (fresh, after A commits) | this brief, the SPEC ONLY (not A's narrative), the XSpec docs in `test/xspec/docs` and `tutorial/`, the existing test code in both repos | `test/xspec-cases/` fixture `.xspec` files expressing spec §8's laws; a Saxon-side golden `x:report` for EVERY fixture, produced through genuine XSpec (spec §6), checked in beside it; findings for C | read A's narrative; change the spec; hand-write a golden (goldens are produced by running Saxon, never authored) |
| **C — review** (fresh, after A+B) | everything incl. both narratives | findings as claim / test / found / change; ▶ CORRECTION marks in spec and fixtures; a verdict per §6 open question in the spec | fix; implement |
| **D — build** (fresh, after C) | everything | `Sources/XSpecKit` + the Swift `TransformInvocation` API + the oracle's `callTemplate`; `test/xspec-driver.lisp` (CL — driver only, no CL engine change is needed, see §4); all skips removed; both gates green | change the laws to pass; start self-hosting stages S1–S3 (each is its own arc) |

## 4. Verified facts (measured 2026-08-21, Swift branch `concurrency/level-2-readers`)

| fact | re-verify |
|---|---|
| XSpec clone at `test/xspec`, UNTRACKED in this repo, own `.git`, `v4.0.3-46-g6309b9ca` (4.1-SNAPSHOT) | `git -C test/xspec describe --tags`; `git status --short -- test/xspec` |
| 780 `.xspec` files under `test/xspec/test` (XSpec's self-tests — stage-3 corpus, NOT v1); 2 top-level tutorial `.xspec` | `find test/xspec/test -name '*.xspec' \| wc -l` |
| XSpec `src/` = 101 XSLT files, all `version="3.0"`, zero Saxon-namespace elements; only foreign ns is expath-pkg metadata | DOM-walk via image (see A's narrative for the form) |
| `compile-xslt-tests.xsl` include-closure = 50 files; inventory includes context-item ×28, where-populated ×7, accumulator(-rule), for-each-group, perform-sort ×1, xsl:document ×3, key, namespace-alias | same walk, following include/import hrefs |
| Live CL run of that compiler over `escape-for-regex.xspec` refuses: `XSLT-NOT-IMPLEMENTED xsl:perform-sort` | `(cl-xml-vocabularies/xslt:transform-to-string XSL SRC)` with both parsed via `parse-file-with-base-uri` — note arg order: stylesheet first |
| CL vocabulary `com.afluentlife.xsl` (63 exports) lacks 7 of the closure's 40 names: context-item, document, global-context-item, matching-substring, non-matching-substring, perform-sort, where-populated (the two `-substring` may be nested-dispatched under analyze-string — verify) | `do-external-symbols` over `(find-package "com.afluentlife.xsl")` diffed against the inventory |
| **STALE as of 2026-08-21 (context-constructor arc, stage D): "CL TRANSFORM's entry surface is already complete for the runner" no longer holds for the named-template shape.** `TRANSFORM`'s `:initial-template`, `:initial-mode`, `:initial-match-selection` (selection distinct from mode — the §2.3.1 fix), `:initial-function`, `:function-arguments`, `:parameters`, `:static-parameters` remain correct for §2.3's actual invocation forms — but `:initial-template` always seeds the source root as context item, which cannot express `x:call template=` with no sibling `x:context` (a genuinely absent context item). The runner's named-template path uses `invoke-template-scenario` (`src/xslt/xslt.lisp`, built 2026-08-21) instead — see spec §4.2/§9. | `(sb-introspect:function-lambda-list 'cl-xml-vocabularies/xslt:transform)`; `(sb-introspect:function-lambda-list 'cl-xml-vocabularies/xslt:invoke-template-scenario)` |
| Swift `Compiler.swift` lacks: accumulator, accumulator-rule, context-item, global-context-item, document, perform-sort, where-populated | `grep -c '"<name>"' Sources/XSLT/Compiler.swift` per name |
| Swift has NO initial-template/mode/function invocation | `grep -rn "initialTemplate\|initialMode\|initialFunction" Sources/XSLT/` → empty |
| Swift tests read source-tree corpora via `#filePath`-relative paths with guard-skip when absent — the pattern XSpecTests reuses to reach `test/xspec-cases/` across the repo boundary | `W3CSuiteTests.corpusURL()` in `Tests/XSLTTests/W3CSuiteTests.swift:87` |
| Saxon here is SaxonC HE in-process (`SaxonCHECore.xcframework` → `Benchmarks/Sources/SaxonXSLT`); wrapper has compile/transform only, no template entry | `ls -la Benchmarks/Frameworks`; `grep -n "func " Benchmarks/Sources/SaxonXSLT/SaxonXSLT.swift` |
| **STALE as of 2026-08-21 (same day, post-A): "no Java Saxon on the machine" no longer holds.** A command-line Saxon EE 12.3 (Oxygen XML Editor's bundled JRE + patched jar, licensed by `licenses/saxon-license.lic` — 30-day eval, `ProductCode=EE-EVAL`, issued 2026-08-14, ~24 days left) was already wired up same-day in `tools/saxon-ee-oracle.lisp` for the schema-aware conformance arc, and was hand-verified against THIS pipeline: `compile-xslt-tests.xsl` then `-it:{http://www.jenitennison.com/xslt/xspec}main` over `escape-for-regex.xspec`, both stages succeeding, producing the genuine `x:report` including the tutorial's deliberately-failing scenario correctly `FAILED`. Separately, homebrew's `saxon` formula (distinct from the installed `saxon-b`, which is Saxon-B 9.1.0.8 / XSLT 2.0 only — a dead end) is Saxon HE 13.0, free, no license file — named as the durable candidate but unverified (not installed, not run). See spec §2.4–§2.5, §6 for what this changes (two golden-generation paths, license-expiry risk, dissolved open question). | `which java` still reports none system-wide; `"/Applications/Oxygen XML Editor/.install4j/jre.bundle/Contents/Home/bin/java" -cp "licenses/:/Applications/Oxygen XML Editor/lib/*" net.sf.saxon.Transform -s:test/xspec/tutorial/escape-for-regex.xspec -xsl:test/xspec/src/compiler/compile-xslt-tests.xsl -o:/tmp/compiled.xsl` then rerun with `-xsl:/tmp/compiled.xsl -it:"{http://www.jenitennison.com/xslt/xspec}main" -o:/tmp/report.xml`; `brew info saxon` for the free-HE candidate |
| XSpec pipeline: compile (`-s:suite.xspec -xsl:compile-xslt-tests.xsl`) → run (`-it:{http://www.jenitennison.com/xslt/xspec}main` → `x:report` XML) → format (reporter XSLT). The report XML is the comparable artifact | `sed -n '409,500p' test/xspec/bin/xspec.sh` |
| `swift test` at the function-space arc's HEAD EXITS 1 (B-4, a real failure) — re-measure your baseline before relying on "green" | `swift test 2>&1 \| tail -5; echo $?` |

## 5. Gate posture

`swift test` green throughout; unbuilt-behaviour fixtures skip with
one reason string (the XSLT30-driver pending idiom). The CL driver
is test code, not engine code, but the CL gate is still owed by any
session that adds it — run `tools/verify-everything.lisp
--dynamic-space-size 3072` before calling D done. Goldens are binary
inputs to tests, not tests — a golden that cannot be regenerated by
the documented oracle command is a finding.

## 6. For session C — where to press

The spec's §10 lists its own open questions. Beyond those: (1) the
comparison semantics in §5 are A's reading of XSpec's docs — C
should reproduce at least the whitespace and `...`-placeholder rules
against Saxon's actual behaviour, not against the docs; (2) the
claim "the two `-substring` names are not real CL blockers" is
unverified; (3) ~~whether `x:report` from SaxonC HE is
attribute-identical to Java-Saxon reports~~ — dissolved 2026-08-21: a
command-line Java Saxon is now the verified oracle path (spec §6
Path 2), so this question doesn't arise where it's used; it only
re-opens if Path 1 (SaxonC HE) becomes the standing generator, in
which case C should measure that direction fresh;
(4) the cross-runner law (spec §8.11) is only as strong as the
shared normalization list — C should look for a divergence the
scrub could be hiding.

## 7. Definition of done (the arc)

1. Spec answering its §-questions with an API table (done, review
   pending).
2. `test/xspec-cases/` fixtures + Saxon goldens + findings (B).
3. Review with ▶ CORRECTIONs and verdicts (C).
4. `Sources/XSpecKit` (parse/run/report/diff), the Swift
   `TransformInvocation` API, oracle `callTemplate`, AND
   `test/xspec-driver.lisp` running the same fixtures against the
   same goldens; all skips removed; `escape-for-regex.xspec`'s
   report matches its Saxon golden on BOTH engines INCLUDING the
   deliberately failing scenario; both gates green (D).
5. Self-hosting stages S1–S3 remain named-not-built; each opens its
   own brief when taken up.

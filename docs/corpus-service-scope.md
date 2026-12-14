# Corpora as a service — scope (play/corpus-service, 2026-09-30)

<!-- audience: contributor -->

**Idea.** The externally-owned test corpora provide a service; a copy on
any one machine is a cache that saves network traffic, not state to keep
in sync. Fill a read-only, version-keyed cache on first use from the
upstream (a tarball of a pinned commit); resolve every corpus path
through one function. No sync step, no symlinks into worktrees, no
write-through hazard, and the corpus version is recorded in the repo.

Draft manifest: [`data/corpora.sexp`](../data/corpora.sexp).

## What was measured

| Question | Answer |
|---|---|
| Does a commit's archive reproduce each checkout? | **Yes, all seven, byte for byte**, once two fill recipes are applied (qt3tests: unzip `xqueryx.zip`; xslt30-test: delete four moved spec files). Without the recipes: 29,048 and 4 files differ (controls). |
| Anything the tarball endpoint would drop? | No `export-ignore`, LFS or submodules in any of the seven, so GitHub's tarball = `git archive` = the tracked tree. |
| Is the file SET load-bearing? | Yes. scaffold-differential and c14n-parity sample every 12th `**/*.xml` under xslt30-test; one extra file moves the gate total (2026-08-29). The cache must be exact, and should carry a tree digest the gate checks. |
| Does anything write into a corpus? | xspec: 9 XSpec run outputs sit beside its tests. No gate suite needs xspec, but a read-only cache will refuse those writes. |
| How big is the code change? | Far smaller than the first estimate of 78 sites. Most `clgrep` hits are prose (benchmark names, docstrings). **27 code sites in 22 files**, below. |

## The code sites (27 in 22 files)

**A. Root definitions — one edit each, everything downstream follows (11):**
`test/qt3-driver.lisp` `*qt3-base-path*`, `*qt3-xqueryx-root*` ·
`test/xqueryx-tests.lisp` `*xqueryx-corpus*` ·
`test/xslt30-driver.lisp` `*xslt30-root*` ·
`test/rdf-suite/driver.lisp` `*rdf-suite-root*` ·
`test/sparql-dawg/driver.lisp` `*rdf-tests-root*` ·
`test/lexical-census-miner.lisp` `corpus-root` ·
`tools/xt-speedo.lisp` `*data*` ·
`tools/rust-stylesheet-census.lisp` `*suite-root*` ·
`tools/xslt-vocab-conformance.lisp` `*current-schema*` ·
`tools/verify-everything.lisp` `+required-corpora+` (becomes a reader of the manifest; `check-corpora`'s refusal stays, and names the fill command).

**B. Inline `(merge-pathnames "test/<corpus>/…" (asdf:system-source-directory …))` (12):**
`test/context-accessors-test.lisp` ×2 · `test/context-matrix.lisp` ·
`test/scope-oracle.lisp` · `test/engine-gaps.lisp` ×2 (schema190a.xsd,
books.xml) · `test/scanner-source-driver.lisp` ×2 ·
`test/streamed-execution-tests.lisp` `%se-books-path` ·
`tools/c14n-parity.lisp` · `tools/scaffold-differential.lisp` ·
`tools/spec-code-conformance.lisp` ×2.

**C. Relative to the CURRENT DIRECTORY — latent bugs today (3):**
`tools/static-typing-calibration.lisp` `(directory "test/qt3tests/*/*.xml")` ·
`tools/reject-machine-converse.lisp` · `tools/typed-delivery-differential.lisp`
(`#P"test/XT-Speedo/…"`). They work only when run from the project root.

**D. Absolute URIs to the primary checkout — latent bugs today (1 site, 4 strings):**
`test/engine-gaps.lisp` `test-gap109-pattern-algebra` —
`file:///<primary-checkout>/test/xslt30-test/…/match02.xml`.
From a play worktree this reads the PRIMARY's corpus; on any machine with
another path it fails.

**Not in scope:** `specs/*.xhtml` are gitignored *build outputs* generated
from tracked `specs/*.xml` (regenerate, don't serve); `specs/retrieved/`
is already a cache with its own route; `src/collation/allkeys*.txt` is read
only by the table generator, not the gate. Generated files
(`crap-data.sexp`, `coverage-index.sexp`) are never shared.

## Design sketch

- **Manifest** `data/corpora.sexp`: name, upstream, commit, `:fill`
  steps, `:files`, and (to add) a tree digest over sorted path + content
  hash after fill.
- **Cache** `$XDG_CACHE_HOME/cl-xml-vocabularies/corpora/<name>-<commit12>/`,
  filled into a temp dir and renamed into place (atomic), then made
  **read-only** — a writer (xspec's outputs, a stray regeneration) fails
  loudly instead of mutating the service. Two versions coexist, so a
  corpus upgrade is a manifest edit and old gates stay reproducible.
- **Transport**: `git archive COMMIT` from a local clone if one exists
  (no network), else `codeload.github.com/<org>/<repo>/tar.gz/<commit>`
  — one request per corpus, immutable, so a warm cache never revalidates.
- **Resolver** `(corpus-root :qt3tests)`: dependency-free, returns the
  cache directory, fills on miss, and refuses offline with the command to
  run. The rdf-suite's `iri-to-path` is the same shape already.
- **Guard**: the gate checks each required corpus's tree digest against
  the manifest before running — the file-set property made executable.

## Phasing

1. **Cache + manifest + `corpus-fill`, zero code change.** Point
   `test/<name>` at the cache (a symlink). Every site keeps working;
   sync disappears; the digest guard lands. Verify: a gate through the
   cache equals today's per-suite counts exactly.
2. **Resolver at the 11 roots (A)** — the bulk of the reach, one edit each.
3. **B, C, D** — the inline sites, and the two latent-bug groups, which
   are worth fixing on their own.
4. **Retire the symlinks**; `remote-gate.sh sync` stops shipping corpora;
   play-worktree stops linking them.

Phase 1 alone removes the housekeeping. Phases 2–4 remove the path
coupling that lets a worktree read the wrong tree.

## Phase 1 — built 2026-09-30

- `tools/corpus-cache.lisp` + `tools/corpus.sh` (`fill`, `verify`, `link`,
  `path`), dependency-free. Digests recorded in `data/corpora.sexp`.
- Transport verified: qt3tests from codeload (18 MB, 1.7 s) has the same
  30,499 files and digest (`789e8982…`) as the checkout. All seven filled
  in 17 s here; on the Apple M4 Max machine from its own clones, same digests.
- Falsified: a write into the cache is denied; a fill against a wrong
  manifest digest is refused and leaves nothing behind; `verify` reports
  a mismatch after one `.ttl` changes.
- The gate's `check-corpora` refuses a required corpus that is present
  but not the manifest's tree (`:unverified`): 4 of 4 against plain
  checkouts, 0 after `link`, exactly 1 in the control.
- `play-worktree.sh new` serves corpora from the cache when the commit
  carries a manifest.

**Landing step (the primary):** after this reaches main, the primary's
gate refuses until its `test/<corpus>` are served from the cache. `link`
leaves real directories alone by design, so move each checkout aside
once (`mv test/qt3tests ~/corpus-clones/qt3tests`, …) and run
`tools/corpus.sh link .`. Later fills of a new commit then come from the
tarball, or from a clone at its new home.

## Not yet verified

- Whether any suite writes into a required corpus during a gate — Phase 1
  with the cache read-only answers it.

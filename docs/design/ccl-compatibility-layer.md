<!-- made: ai-drafted -->
# A compatibility layer for Clozure CL: design

internal record of 2026-12-09, decision of 2026-12-09 (David, 2026-12-09: "For further compatibility I have
installed Clozure CL … Initial goals can be modest - design and build the
compatibility layer"). Written as a DESIGN; David's answers (2026-12-09) are
recorded at each question in section 7: decisions of 2026-12-09 (the rename, done by
internal record of 2026-12-09), 2366 (the rule, below, adopted), 2365 (CCL measured, not
supported) and 2369 (questions 3, 4, 5, 7 and 8 as recommended). Every `ccl:` name below was looked up in the running
Clozure CL 1.14 (`~/play/ccl/1.14/ccl/darm64cl`, darwinarm64) on the Apple M5 Max machine —
`find-symbol` for its status, `arglist`/a call for its contract, CCL's own
source under `~/play/ccl/1.14/ccl/` where a value order mattered — never from
memory. A name written `ccl:x` is exported from CCL; `ccl::x` is internal.

## 1. Where the engine reaches its implementation today

Two populations, both in `data/sbcl-dependence.sexp` (the census,
docs/sbcl-dependence.md):

- **Behind the facade.** `src/host/facade.lisp`, package
  `CL-XML-VOCABULARIES/HOST`, which engine packages reach by the local nickname
  `host` (`host:dynamic-usage`). 54 exports: SBCL's INTERNAL names (SB-KERNEL,
  SB-INT, SB-SYS, SB-VM, SB-DI, SB-IMPL, SB-PCL, SB-UNIX), contained there since
  internal record of 2026-12-06 for upgrade safety. The dependency-pins label fails on any other src/
  file naming an internal package.
- **At the sites.** Every EXTENSION and CONTRIB name (SB-EXT, SB-THREAD, SB-MOP,
  SB-GRAY, SB-UNICODE, SB-POSIX, SB-SIMD-NEON, …) is written where it is used. In
  src/ alone: 62 files; the DOM alone has ~120 code references (70 of them
  `sb-ext:octets-to-string` / `sb-ext:string-to-octets`), the threads of
  engine-scope, the Unicode properties of src/text and src/collation.

And a third the census cannot see, found by this plan: **SBCL extensions that are
not symbols** — `make-hash-table`'s `:weakness` and `:synchronized` keywords (80
`:weakness` uses in src/), external-format designators such as
`'(:utf-8 :replacement #\?)`, and `#+sbcl` reader conditionals (8 in src/). The
census scanner reads `SB-` tokens only, so these are invisible to it.

## 2. The seam: one interface, a backend per implementation

The facade is already the seam; it needs only to stop being SBCL's alone.

- **The interface** is the package. Its `defpackage` moves, unchanged, out of
  facade.lisp into `src/host/interface.lisp`, loaded on every implementation,
  with the one condition every backend may signal: `host:unsupported`, naming
  the facade name and the implementation.
- **The SBCL backend** is `src/host/facade.lisp` as it is, less its defpackage:
  byte-for-byte the same definitions, the same inlining, so the SBCL build's
  behaviour cannot move.
- **The CCL backend** is `src/host/ccl.lisp`: a definition for EVERY export,
  each of one of three kinds, said in its docstring:
  - *equal* — CCL's own name with the same contract (or converted to it: CCL's
    float bits are unsigned where SBCL's are signed, so the wrapper converts);
  - *portable* — a portable form, its cost or loss named (ARRAY-TOTAL-SIZE for
    an array header's capacity; `(fdefinition name)` replaced for ENCAPSULATE,
    which loses the original's identity as the census already says);
  - *refusal* — a call signals `host:unsupported` naming the feature; a name that
    is never reached on CCL costs nothing, and one that is reached fails with a
    sentence, not an undefined function.
- **Selection** is ASDF's, in a system of the layer's own,
  `cl-xml-vocabularies/host` (module `src/host`):
  `(:file "interface") (:file "facade" :if-feature :sbcl) (:file "ccl" :if-feature :ccl)`.
  No `#+` in the backends themselves. The trunk depends on it, and so do the
  systems that had no dependency at all (`/records`, `/xdm-map`), which reach
  the implementation too (step core-load: they were the first two blockers
  of 34 systems; Question 8).
- **Extensions that are not symbols** go behind the interface the same way:
  `host:make-hash-table*` (`:weakness`, `:synchronized`, a named test) and
  `host:define-hash-table-test`. On SBCL each compiles, at a call written
  whole, as the form the site wrote before (a compiler macro, a macro).

Plan-1004 kept the package's name, CL-XML-VOCABULARIES/SBCL, and its
directory. Plan-1005 renamed them (Question 1, decision of 2026-12-09): the package is
CL-XML-VOCABULARIES/HOST, the directory `src/host`, the system
`cl-xml-vocabularies/host`, and the sites write `host:NAME`. For one release
the old names still worked: the package answered to CL-XML-VOCABULARIES/SBCL,
every engine package had the local nickname `sbcl` beside `host`, and
`cl-xml-vocabularies/sbcl` was a system with no components that depended on
`/host` alone. All three shipped in 0.1.0 and are removed in 0.2.0: code
writes `host:NAME` (or CL-XML-VOCABULARIES/HOST:NAME) and depends on
`cl-xml-vocabularies/host`. dependency-pins checks that they stay gone.

### The rule (adopted: decision of 2026-12-09, 2026-12-09)

**src/ names no `SB-` package outside the SBCL backend**
(`src/host/facade.lisp`). The rule covers internals, extensions and contribs
alike. Each extension name that src/ uses becomes an export of the layer:

- its SBCL definition is an inlined call of the same name, so SBCL's
  compiled code does not change;
- its CCL definition is an equal, a portable form or a refusal (§2).

The rule is what makes a second implementation one file per implementation.
dependency-pins enforces it.

**Where it stands.** The rule is in REPORT-ONLY mode (internal record of 2026-12-09):

- dependency-pins prints the ledger (`sbcl-dependence:rule-ledger`). It lists
  each src/ site outside the backend that names an SB- package, grouped by
  concern, with the census names the site reaches.
- dependency-pins counts the ledger as one passing note and never fails on
  it.

The sites move behind the layer one concern at a time, in later plans. When
the last concern has moved, the report becomes a failing check.

The ledger is the census's, so it shares the census's blind spot (§1). It
cannot see `:weakness`, `:synchronized`, external-format lists or `#+sbcl`.
Those sites need their own count before the rule can fail on them.

**Alternatives rejected.**
- *Shim packages named SB-EXT, SB-THREAD … in CCL.* Every reader conditional
  and every library that asks `(find-package "SB-EXT")` to detect SBCL would be
  lied to, and the census would count CCL's shims as SBCL's names.
- *`#+sbcl`/`#+ccl` at each site.* ~360 sites, the seam scattered back over 62
  files, and a census that cannot say which arm a site has.
- *trivial-garbage, trivial-gray-streams, float-features, CFFI, cl-unicode.* The
  census's "alternative" column names them, and some would serve; each is a
  dependency the engine does not have (Question 3). closer-mop and babel and
  ironclad ARE already dependencies and are used where they serve.

## 3. Per concern: what CCL 1.14 offers

The concerns are the census's own (`(sbcl-dependence:concerns)`). "Engine does"
is the CCL backend's kind for a facade name, or the plan for a site name once it
moves behind the facade.

| Concern | CCL 1.14 offers (verified) | No equal | Engine does |
|---|---|---|---|
| memory and the collector | `ccl:gc`; `ccl::%usedbytes` (values dynamic static library frozen — CCL source l0-misc.lisp); `ccl::%get-gc-count`; `ccl::*post-gc-hook*` (internal variable); `ccl:terminate-when-unreachable` (finalizers); `ccl:lisp-heap-gc-threshold` / `set-lisp-heap-gc-threshold`; `ccl::total-bytes-allocated`; `ccl::%shrink-vector`; weak hash tables by `make-hash-table :weak`, **EQ tables only** ("Only EQ hash tables can be weak") | weak vectors and weak pointers (no `WEAK-POINTER` name in CCL); `primitive-object-size`; a dynamic-space size | `dynamic-usage`, `*gc-epoch*`: equal. Weak vectors: refusal (`weak-vector-p` answers NIL, truly, since none exists). The host guard (engine-scope) needs a heap ceiling CCL does not give: SBCL-only until decided (Question 5). `:weakness` on a non-EQ table: no equal — the call must drop to a strong table or refuse (Question 4) |
| raw array storage | `ccl::array-data-and-offset` (data vector and offset); `ccl::%shrink-vector` | the header writes `(setf %array-available-elements)`, `%set-array-dimension`; NEON (`sb-simd`) | `%array-data`, `with-array-data`, `%array-displaced-p`, `%array-fill-pointer`: portable through `array-data-and-offset` / standard accessors. `%vector-raw-bits`: portable (eight AREFs). In-place trim: refusal — the caller copies (ADJUST-ARRAY), its cost named in the census. NEON: the scalar loop already beside it (byte-scan.lisp reads it under `:arm64` + the simd feature) |
| numbers and float bits | `ccl::double-float-bits` (values high low, high UNSIGNED), `ccl::single-float-bits` (unsigned), `ccl::double-float-from-bits`, `ccl::host-single-float-from-unsigned-byte-32`, `ccl::%make-ratio`, `ccl:external-call "log10"` (1000d0 → 3.0d0 exactly), `ccl:get-fpu-mode` / `ccl:set-fpu-mode` (masking `:invalid :division-by-zero :overflow` gives NaN and ∞, verified), `ccl::double-float-positive-infinity` / `-negative-` (internal variables), `ccl::nan-or-infinity-p` (internal) | an exported `float-nan-p` / `float-infinity-p` | Float bits: equal, sign-converted. `with-float-traps-masked`: equal through the FPU mode, `:divide-by-zero` written `:division-by-zero`. `%log10`: equal by foreign call. NaN/∞ tests at sites: portable (`(/= x x)`; `(> (abs x) most-positive-double-float)`) once behind the facade |
| the control stack | `ccl::%get-frame-ptr`, `ccl::%stack-area-usable-size` (internal) | the thread's stack bounds as SBCL's thread structure gives them | `current-sp`, `current-thread-offset-sap`, the slot numbers: refusal. The deep-path headroom check is SBCL-only until a CCL reading of the stack area is written and measured (Question 5) |
| introspection, debugging and coverage | `ccl:arglist`; `ccl:map-call-frames`, `ccl:print-call-history`, `ccl:function-name`; `ccl:caller-functions`; `ccl:find-definition-sources`, `ccl:source-note-filename`; `ccl:advise` / `unadvise` / `advisedp`; `ccl::encapsulate` (internal, another signature); the MOP exported from CCL (`ccl:class-slots` …, also `openmcl-mop`); the class `ccl:no-applicable-method-exists`; coverage: `ccl:*compile-code-coverage*`, `report-coverage`, `reset-coverage`, `save-coverage-in-file` | SB-DI's frame objects as values; xref packed data; code-object internals | `%fun-lambda-list`: equal (`ccl:arglist`). `no-applicable-method-error`: equal (the type `ccl:no-applicable-method-exists`, verified to be what an unmatched generic function signals). The frame walk (`top-frame`): portable answer NIL — a runtime error then names no engine function, which the walk already allows. `encapsulate` and kin: portable (a wrapper in the function cell). Code graph, type graph, CRAP and coverage tools: SBCL-only (tools/, test/) |
| compiler and structure internals | — | `sb-int:info`, defstruct descriptions, IR1 | `info`: refusal (docrecord's symbol-defined-p is its one src/ caller). tools/ and test/: SBCL-only |
| the reader and packages | `ccl:package-local-nicknames`, `ccl:add-package-local-nickname` (and the feature `:package-local-nicknames`) | package locks (`package-locked-p` absent); the reader's backquote depth (CCL has `ccl::*backquote-stack*`, not the same thing) | `*backquote-depth*` / `with-backquote-depth`: refusal (code-dom's builder). Local nicknames: portable already (defpackage `:local-nicknames` reads in CCL). Package locks: SBCL-only (tests) |
| text: Unicode, encodings, streams and digests | `ccl:decode-string-from-octets`, `ccl:encode-string-to-octets`, `ccl:lookup-character-encoding` (NIL for an unknown name), the class `ccl:decoding-problem`; Gray streams in `ccl:`/`gray:` (`fundamental-character-input-stream`, `stream-read-char`, `stream-write-byte`, `fundamental-binary-output-stream`) | Unicode properties (no general category, case mapping beyond CHAR-UPCASE, normalization: none found by `apropos`); MD5 | `get-external-format`: equal. `octets-to-string`/`string-to-octets` at sites: equal once behind the facade. Unicode: the engine's own tables, src/text/owned-unicode.lisp, are the portable answer for what they cover; what they do not (normalization, age, general category for collation) is the largest CCL gap — named, not built. MD5: ironclad (a dependency already) |
| foreign calls and raw pointers | `ccl:external-call`, `ccl:%null-ptr`, `ccl:%inc-ptr`, `ccl:%ptr-to-int`, `ccl:%int-to-ptr`, `ccl:with-pointer-to-ivector` (which is `ccl::without-gcing` around `ccl::%vect-data-to-macptr`, CCL source lib/macros.lisp), `ccl:rlet`, `ccl:make-record`, `ccl:free`, `ccl:foreign-symbol-address` | — | `sap+`, `sap-int`, `vector-sap`, `with-pinned-objects`: equal, in CCL's own pattern (a macptr filled by `%vect-data-to-macptr` while the GC is held off). sb-alien in tools/test: SBCL-only |
| files, environment, clocks and sockets | `ccl::fd-open`, `ccl::fd-read`, `ccl::fd-close`, `ccl::%fstat` (values ok mode size mtime ino uid blksize usec gid dev rdev — CCL source linux-files.lisp), `ccl::%mkdir`, `ccl::%strerror`, `ccl::getpid` (internal: CCL's own `-errno` convention); `#$O_RDONLY` 0, `#$S_IFMT` 61440, `#$S_IFREG` 32768, `#$EEXIST` 17 from CCL's interface database; `ccl:getenv`, `setenv`, `unsetenv`; `ccl:native-translated-namestring`; `ccl:delete-directory`; `ccl::%monotonic-time`; `ccl:make-socket`, `accept-connection`, `socket-error` | — | The facade's `unix-*`: equal, each kept to SBCL's `(values X 0)` / `(values NIL ERRNO)` contract; the constants from `#$`. Sites (`native-namestring`, `posix-getenv`): equal or uiop once behind the facade |
| processes, signals and the command line | `ccl:run-program`, `external-process-status`, `-id`, `-output-stream`, `signal-external-process`, `ccl:*command-line-argument-list*`, `ccl:quit` | fork/waitpid as sb-posix gives them; SIGCHLD handlers | tools/ and test/ only: uiop:run-program where it serves, else SBCL-only |
| threads, locks, atomics and time bounds | `ccl:process-run-function`, `make-lock`, `with-lock-grabbed`, `make-semaphore`, `signal-semaphore`, `wait-on-semaphore`, `timed-wait-on-semaphore`, `join-process`, `all-processes`, `*current-process*`, `process-interrupt`, `process-allow-schedule`, `process-wait-with-timeout`, `make-read-write-lock`; `ccl::atomic-incf` / `atomic-decf` (internal macros) | condition variables (waitqueues), mailboxes, `with-timeout`, deadlines, a memory barrier name | Mutexes, threads, semaphores: equal. A waitqueue: portable (a semaphore and a count). Mailboxes (sb-concurrency, the DOM's): portable (a lock, a queue, a semaphore). `with-timeout`/deadlines: SBCL-only until needed. bordeaux-threads would serve all of it and is not a dependency (Question 3) |
| language extensions | `ccl:defglobal`, `ccl:defstatic`; `make-hash-table :hash-function` (CCL's own keyword); `ccl::%sym-global-value` (internal) | `always-bound` as a declaration | `define-hash-table-test` (records): portable through `:hash-function`. `always-bound`: drop the declaration (a speed hint only) |

**The other three hosts.** The CCL backend is written for CCL, not for one
platform: the `#$` constants come from each host's interface database
(darwin-arm64-headers here; darwin-x86 on the x86-64 Intel Mac, linux-x86 on the x86-64 Linux machine, each in
its own `~/play/ccl/1.14/ccl/`), and `ccl::%fstat`'s value order is the same
for darwin and linux (CCL's source). What each would need: the Apple M4 Max machine (darm64cl,
darwinarm64) nothing but this plan's driver; the x86-64 Intel Mac (dx86cl64) and the x86-64 Linux machine
(lx86cl64) the driver's binary name, a run of the facade's load check (§4) to
confirm `ccl::double-float-bits` and `ccl::%usedbytes` behave as on arm64, and
— for the DOM later — x86-64's lack of the NEON path (the scalar loop, already
selected by feature). None was run here.

## 4. The census grows a second implementation

Each census entry gains one key, `:ccl`, a plist:

```lisp
:ccl (:name "CCL::FD-OPEN" :status :internal :how :equal)   ; or :portable, :refusal, :sbcl-only
```

`:how` is the CCL backend's kind for a facade name, and for a site name the
plan above (`:sbcl-only` for a tools/ or test/ use the engine never makes on
CCL). `:name` is absent where `:how` is `:refusal`, `:sbcl-only`, or a
portable form uses no CCL name. The census's `:checked` history takes records
`(:ccl "1.14" :platform "arm64 macOS" …)` beside SBCL's. The renderer adds a
column "Clozure CL" to the by-concern table, and REGENERATE keeps `:ccl` as it
keeps `:alternative` (hand-kept, never read off the trees). The first column
written is the facade's 54 names (step census-row); the site names follow as they
move behind the facade.

## 5. The check: a label that holds the layer to the census

dependency-pins grows three arms (sketched; not built here):

1. **Every export has a backend definition, in every backend** — in SBCL the
   facade's forms; for CCL, read off `src/host/ccl.lisp` textually from the
   SBCL image (each export the name of a top-level form), and, when a CCL
   image is at hand, `fboundp`/`macro-function`/a type/a constant asked there.
2. **Every census row that src/ reaches has a `:ccl` decision**, and every
   `:ccl :name` resolves in CCL 1.14 with the status written — CCL's analogue of
   SBCL's CHECK, run by a CCL script, recorded in `:checked`.
3. **Every refusal is named**: a `:how :refusal` row's CCL definition signals
   `host:unsupported` with the facade name, and nothing else in ccl.lisp does.

The census scanner should also learn the non-symbol extensions of §1
(`:weakness`, `:synchronized`, external-format lists) as entries of their own,
or they stay invisible to every arm.

## 6. Where this plan stops (the first rung)

The layer, the trunk (the vocabulary packages) and the value layer that
reaches SBCL only through the layer load cold in CCL: `/records`, `/xdm-map`,
`/coercion-kernel`, `/atomic-types`, `/typing-kernel`, `/datetime`,
`/sequences`, `/types`, `/xnum`, `/reader`. The DOM does not: its sites write
SB-EXT, SB-THREAD, SB-CONCURRENCY, SB-GRAY, SB-MOP and SB-SIMD-NEON directly
(src/text's SB-THREAD and SB-UNICODE first), and moving them behind the
interface is the rule of Question 2, well past one step's ~300 lines. XPath's
syntax depends on heddle, another repository, whose `src/charset.lisp` names
SB-THREAD: it needs heddle's own layer, or heddle on this one (Question 9).
The smoke subset is therefore the value layer — lexical forms read, numbers
and date-times written canonically, records and maps — compared with SBCL;
parse-and-serialize waits for the DOM. internal record of 2026-12-09
is the per-system answer.

## 7. Questions for David

1. **Rename the facade's package and directory** (CL-XML-VOCABULARIES/SBCL →
   CL-XML-VOCABULARIES/HOST, src/sbcl → src/host; the nickname `sbcl` in 15
   package definitions)? *Recommendation:* yes, once Question 2 is decided, in
   one mechanical plan; keep `sbcl` as a second nickname for a release.
   REFERENCE-LEVEL (a package name other systems may read).
   **Decided:** yes (decision of 2026-12-09). Plan-1005 did it, with a one-release
   alias (§2).
2. **Adopt the rule "src/ names no SB- package outside the SBCL backend"**
   (extensions and contribs too), enforced by dependency-pins, and move the
   ~250 src/ sites behind the facade concern by concern, DOM first?
   *Recommendation:* yes; it is the one rule that makes a second implementation
   a matter of one file per implementation. REFERENCE-LEVEL (it changes what
   the dependency-pins rule promises).
   **Decided:** yes (decision of 2026-12-09). The rule is written in §2. Plan-1005 added
   it to dependency-pins in report-only mode; the sites move in later plans.
3. **Third-party compatibility libraries** (bordeaux-threads, trivial-garbage,
   trivial-gray-streams, float-features, CFFI): admit any as a dependency?
   *Recommendation:* no for now — the facade's CCL arm covers each with CCL's
   own names in a few lines; revisit if a third implementation is asked for.
   **Decided:** as recommended (decision of 2026-12-09).
4. **Weak tables on CCL** (only EQ tables can be weak there; the engine asks for
   weak EQUAL/EQL tables in places): strong tables on CCL (memory held longer),
   or a refusal? *Recommendation:* strong tables, each such site named in the
   census as a CCL memory cost.
   **Decided:** as recommended (decision of 2026-12-09).
5. **The host guard and the stack headroom check on CCL**: declare them
   SBCL-only (the engine on CCL runs unguarded: a deep path or a large document
   can exhaust the heap or the stack with CCL's own error), or build CCL
   readings of the heap and the stack area? *Recommendation:* SBCL-only for
   now, the guard's absence reported once when the engine starts on CCL.
   **Decided:** as recommended (decision of 2026-12-09).
6. **Is CCL a supported implementation** (gated, in the release's
   compatibility claims, `:long-description` "An XML processing stack for
   SBCL"), or a compatibility target measured but not promised?
   *Recommendation:* measured, not promised, until the DOM and XPath load and a
   CCL smoke label exists. REFERENCE-LEVEL (a public claim).
   **Decided:** measured, not supported (decision 2365).
7. **Unicode on CCL**: CCL exports no general category, normalization or
   full case mapping. Extend the engine's owned tables (src/text) to cover
   everything SB-UNICODE gives today, which would also free the engine from
   SB-UNICODE on SBCL? *Recommendation:* yes, as its own plan; it is the largest
   single gap and the one with a benefit on SBCL too.
   **Decided:** as recommended (decision of 2026-12-09).
8. **The layer as a system of its own** (`cl-xml-vocabularies/sbcl`, built in
   step core-load), on which `/records` and `/xdm-map` — described until now as
   having no dependencies — now depend? *Recommendation:* yes; it is the
   one dependency every system may take, and it reaches no other repository,
   so the trunk rule's dist walk is unchanged (dependency-pins passes).
   **Decided:** as recommended (decision of 2026-12-09). The system is now
   `cl-xml-vocabularies/host`.
9. **heddle** (a sibling repository), on which XPath's syntax and the regex
   engine depend, reaches SBCL directly across its src/ (read, not loaded,
   here): SB-THREAD mutexes, `barrier` and `*current-thread*`;
   `sb-ext:compare-and-swap` (about a dozen sites), `octets-to-string`,
   `string-to-octets`, `with-locked-hash-table`; SB-MOP; `sb-int:info`; and
   SIMD loads through SB-KERNEL and `sb-simd`. CCL first fails at
   `src/charset.lisp`. Give heddle the same seam (a layer of its own), or let
   heddle depend on this one? *Recommendation:* heddle's own layer, since heddle
   must not depend on cl-xml-vocabularies; its own plan, in its own
   repository. REFERENCE-LEVEL (another repository).
   **Open.** None of the decisions internal record of 2026-12-09 was given (2365, 2366, 2367,
   2369) covers this question. See internal record of 2026-12-09's report.

## Authority

`(authority:check-intent (list :goal :design …))`, run from the pinned SBCL
image before this design was written, answered REDIRECT,
`build-needs-narrative-open`; the narrative entry was opened first
(internal record of 2026-12-09), as internal record of 2026-11-29 did.

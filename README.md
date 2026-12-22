# cl-xml-vocabularies

XPath, XSLT and XQuery in Common Lisp, with XML Schema, RELAX NG, Schematron, RDF and SPARQL, tested on W3C suites

<!-- made: ai-drafted -->

An XML processing stack for SBCL and Clozure CL. It includes an XML reader, XPath 3.1 and the 4.0
drafts, XSLT 3.0 and the 4.0 draft, XQuery 3.1 and XQueryX, XML Schema 1.1
types, RELAX NG, ISO Schematron, XLink, XPointer, XInclude, RDF 1.1 and
SPARQL 1.1. XML namespaces map to Lisp packages and schema types to CLOS
classes.

MIT licence ([`LICENSE`](LICENSE)). Third-party material in the tree keeps
its own licence ([`NOTICE`](NOTICE)).

After the [install](#install), one line loads the engine:

```lisp
(ql:quickload :cl-xml-vocabularies/impl)
```

Then parse a document and ask XPath of it. The comment is what the form returns:

```lisp
(cl-xml-vocabularies/eval:evaluate-xpath "string-join(//item, ' and ')"
 :environment (cl-xml-vocabularies/eval:make-environment
               :context-item (cl-xml-vocabularies/dom:parse-xml
                              "<menu><item>tea</item><item>cake</item></menu>")))
;; => "tea and cake"
```

[Four more examples](#examples) of the Lisp API follow the table of contents.

Its newest recorded gate run, at commit `575d76a7`, passed 466,668 checks
with no unexpected failure. Its 584 known failures are booked by name, each
with its reason. None is counted as a pass. Among the suites,
31,505 of the 31,821 cases of W3C's XPath and XQuery 3.1 test suite pass
([Conformance, measured](#conformance-measured)).

## Table of Contents

- [Examples](#examples)
- [Background](#background)
- [Install](#install)
- [Usage](#usage)
- [Conformance, measured](#conformance-measured)
- [Performance, measured](#performance-measured)
- [Not supported](#not-supported)
- [Extensions](#extensions)
- [Documentation](#documentation)
- [Maintainers](#maintainers)
- [Contributing](#contributing)
- [License](#license)

## Examples

Type these in order at one SBCL prompt, after the load line above. The
comment after a form is what it returns. The gate runs every one as it is
printed here. [`docs/usage.md`](docs/usage.md) has the rest.

**Trees in, trees out.** Parse once, ask XPath of the tree, transform it,
and ask XPath of the result, with no text in between:

```lisp
(defparameter *order*
  (cl-xml-vocabularies/dom:parse-xml
   "<order><item price='3'>tea</item><item price='4'>cake</item></order>"))

(defun xpath (expression node)
  (cl-xml-vocabularies/eval:evaluate-xpath
   expression
   :environment (cl-xml-vocabularies/eval:make-environment :context-item node)))

(xpath "sum(/order/item/@price)" *order*)
;; => 7.0d0

(defparameter *bill-sheet*
  (cl-xml-vocabularies/dom:parse-xml
   "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'>
      <xsl:param name='currency' select='\"AUD\"'/>
      <xsl:template match='/order'>
        <bill currency='{$currency}'><xsl:value-of select='sum(item/@price)'/></bill>
      </xsl:template>
    </xsl:stylesheet>"))

(defparameter *bill*
  (cl-xml-vocabularies/xslt:transform *bill-sheet* *order*))

(xpath "string(/bill/@currency)" *bill*)
;; => "AUD"
```

**Parameters.** An alist from the name of an `xsl:param` to its value, a
string or a number for instance:

```lisp
(cl-xml-vocabularies/xslt:transform-to-string
 *bill-sheet* *order* :parameters '(("currency" . "EUR")))
;; => "<?xml version=\"1.0\" encoding=\"UTF-8\"?><bill currency=\"EUR\">7</bill>"
```

**Your own documents.** A function that `doc()` and `document()` ask first.
It is given the URI and returns a parsed document, or `nil` to let the
engine look for it:

```lisp
(defun my-documents (uri)
  (when (string= uri "shop:rates")
    (cl-xml-vocabularies/dom:parse-xml "<rates><eur>0.6</eur></rates>")))

(cl-xml-vocabularies/xslt:transform-to-string
 (cl-xml-vocabularies/dom:parse-xml
  "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'>
     <xsl:template match='/'>
       <eur><xsl:value-of select='sum(//@price) * doc(\"shop:rates\")/rates/eur'/></eur>
     </xsl:template>
   </xsl:stylesheet>")
 *order*
 :document-resolver #'my-documents)
;; => "<?xml version=\"1.0\" encoding=\"UTF-8\"?><eur>4.2</eur>"
```

**Streams.** The result is written to a binary stream as the transform makes
it; `octet-sink-finish` writes the last bytes and leaves the stream open. No
function takes an input stream, so the source's bytes are read from the
stream first, to its end. The stylesheet's `xsl:output` is not consulted
here: the sink's own arguments say how to write.

```lisp
(defun bill-stream (in out)
  (let ((sink (cl-xml-vocabularies/dom:make-octet-sink :out out)))
    (cl-xml-vocabularies/xslt:transform
     *bill-sheet*
     (cl-xml-vocabularies/dom:parse-xml
      (alexandria:read-stream-content-into-byte-vector in))
     :result-sink sink)
    (cl-xml-vocabularies/dom:octet-sink-finish sink)))

(with-open-file (o "order.xml" :direction :output :if-exists :supersede)
  (write-string "<order><item price='5'>jam</item></order>" o))

(with-open-file (in "order.xml" :element-type '(unsigned-byte 8))
  (with-open-file (out "bill.xml" :element-type '(unsigned-byte 8)
                                  :direction :output :if-exists :supersede)
    (bill-stream in out)))

(uiop:read-file-string "bill.xml")
;; => "<bill currency=\"AUD\">5</bill>"
```

A stream's reader is never sent something that is later taken back: what an
`xsl:try` might undo is held until it is decided. If the run fails after
output has left, what left stays, and the error says so. `transform` can
also report each result document as it completes (`:on-result-complete`)
and how far a streamed source has been read (`:progress`).
[docs/usage.md](docs/usage.md#what-a-consumer-of-a-result-is-told) has the
details.

## Background

<!-- FOR DAVID: your own account of why you built this goes here, in your words.
     This place was left empty on purpose (decision of 2026-12-06's lane); nothing has been
     written for you. Delete this comment when the paragraph is in. -->

One maintainer builds this engine with AI coding agents
working in parallel; every change lands through one gate, a script that
runs the W3C test suites and the project's own checks and must report
`STATUS: GREEN`. [`docs/how-this-is-built.md`](docs/how-this-is-built.md)
describes that way of working, what each part of it has cost and where
each has failed.

Comments and documents cite the project's process records, where each
change was planned, measured and falsified. Those records are not
published: in the published tree such a citation reads "internal record of"
and the record's date, and a decision the maintainer took reads "decision
of" and its date. Each tells you when, not a page you can open.

**Saxon.** Saxon-HE is open source under the MPL-2.0, and none of it is copied
here. It is run as a black box, its outputs and times compared with this
engine's. Its source was read for this project once: in November 2026 one agent
session, which wrote no engine code, read Saxon-HE 13's source and
described in ordinary terms, with no code and no names from it, which general
techniques it uses. A script checked the description against the source's
names and comments, and it was reviewed and approved before any implementer
saw it. Parts of it were given to work on the joins, sorting, copying, the
parse and the transform
([`docs/techniques/`](docs/techniques/README.md#where-saxons-technique-was-an-input)
says which); the description itself is not published. Whoever writes code here,
person or agent, never opens, searches for or copies Saxon's source. Whether
an AI model met it in training is not something this project can know.

## Install

You need SBCL (the latest release or one from the 12 months before it;
[below](#dependencies) says which are measured) or Clozure CL (below), git
and curl. Nothing else is assumed: the steps below start from an empty home
directory. **On Windows**, follow
[`WINDOWS-INSTALL.md`](WINDOWS-INSTALL.md) instead: the same steps in
PowerShell, and the time-zone pack Windows needs.

### Dependencies

- **SBCL and Clozure CL are supported.** This is an early release, and
  Clozure CL support is new in it. SBCL is described first, then Clozure CL.
- **SBCL: the latest release and every release of the 12 months
  before it.** The code uses SBCL extensions directly
  (`sb-ext`, `sb-unicode`, `sb-thread`, `sb-concurrency`, `sb-introspect`,
  `sb-posix`, `sb-md5`, `sb-mop`) and the systems `:require` SBCL contribs
  unconditionally when loaded on SBCL (Clozure CL is below). Each release
  is gated on the oldest and the newest SBCL of that window by the full
  gate, and on every version between by the census check below
  ([`docs/dist-readiness.md`](docs/dist-readiness.md#sbcl) says how).
  Measured for this tree: on arm64 macOS (macOS 27), SBCL 2.6.6 to 2.6.11
  load the engine and every system of its three `.asd` files and pass the
  census check; 2.6.6 and 2.6.11 ran the full gate against 2.6.9's.
  2.6.11 moved no failing case. 2.6.6 moved five checks, none of them a
  wrong answer: three performance limits (byte scanning is slower without
  `sb-simd`; the other two were within their limits when run alone), a
  memory test that counts what the garbage collector can still reach
  (2.6.6 leaves one more chunk of a streamed average reachable, and the
  amount stays bounded), and one cold-compile check that passed when run
  alone. SBCL 2.5.11 to 2.6.5, in the window by date, do not run on
  macOS 27 at all (SBCL 2.6.6 moved a fixed memory address for it), and before
  2.6.7 SBCL has no `sb-simd` on arm64, so byte scanning takes its scalar
  loop. On x86-64 Linux (Ubuntu 24.04), all thirteen, SBCL 2.5.11
  to 2.6.11, load the engine and every system of its three `.asd` files (the
  two contrib systems that need lwcells, and three systems whose dependencies
  were not installed there, aside) and pass the census check; 2.5.11 and
  2.6.11 ran the full gate against 2.6.9's. 2.6.11 moved no failing case.
  2.5.11 moved 22 grouping cases, a wrong answer: before 2.6.2 SBCL rounds a
  ratio to a float wrongly, and the grouping keys used that rounding (repaired:
  they use the engine's own). Four cases still move there: three float tests
  whose reference is that same SBCL rounding, and one case that fails on
  every version but records a different failure. On x86-64 Windows
  (Windows 11, the official sbcl.org installers), all thirteen, SBCL 2.5.11
  to 2.6.11, load the engine and every system of its three `.asd` files; the
  census check fails the same eleven names on every version, 2.6.9 included —
  POSIX and Unix-signal functions SBCL for Windows does not have (file locking,
  symbolic links, `SIGCHLD` and the like), which the code reads only off
  Windows or by name. 2.5.11 and 2.6.11 ran the Windows parity gate (the
  W3C suites and nine engine suites, each case compared with Linux at the same
  commit) against 2.6.9's. 2.6.11 moved no case. 2.5.11 moved the same three
  float tests as on Linux, and nothing else. On ARM64 Windows, SBCL 2.6.11
  was measured once: every system loads, and no W3C corpus case gives a
  different result than on x86-64 Windows or Linux.
  [`WINDOWS-INSTALL.md`](WINDOWS-INSTALL.md) is the Windows install, with
  the differences that come from the platform.
  The development pin is SBCL 2.6.9: development, and every performance
  number this README gives, use it. Why a window and not any SBCL: besides the
  exported extensions above, `src/`
  reaches into SBCL internals that SBCL does not promise to keep between
  releases (names in `sb-kernel`, `sb-impl`, `sb-vm`, `sb-int` and
  `sb-unix`, for example array storage, raw float bits, float trap modes,
  the control stack, system calls and function encapsulation), all of them
  in one file, `src/host/facade.lisp`, which the rest of `src/` calls; and
  some behaviour differs by platform (on arm64 the float-mode switch
  compiles inline; on x86-64 it is a call). A version outside the window
  is not gated, so it is a change to check. On another SBCL, an internal name that
  is missing stops the load at the file that reads it, with an error that names it
  (for `src/`, the facade); a load that finishes does not show that the
  answers are right, so run the gate before relying on it.
  [`docs/sbcl-dependence.md`](docs/sbcl-dependence.md) is the census of
  every SBCL name the code uses — what each is for, whether SBCL exports
  it, its sites and its alternative — with the upgrade's steps in order and
  what each failure means; the gate's dependency-pins label holds the
  census against the running SBCL and reports a version other than the pin.
  To move to another SBCL, follow those steps, then run the whole gate
  ([`docs/testing.md`](docs/testing.md)) on each platform before relying
  on it.
- **Clozure CL: the reference is master at commit a150bf4b; the 1.14
  release is a second run.** For Clozure CL, "supported" means two
  things, both measured. Every system this
  repository defines loads, from cold (60 of 60, on master and on 1.14,
  arm64 macOS). And the W3C test cases the gate runs give the same result
  on Clozure CL as on SBCL, case by case. The gate checks this in the same
  run: a cold Clozure CL child runs the cases, the gate's SBCL runs them
  too, and each case's outcome and error code are compared. Its labels
  are `ccl-smoke` (DOM and XPath expressions, compared value by value),
  `ccl-qt3` and `ccl-qt3-full` (every QT3 test set the gate runs),
  `ccl-xslt30` (the XSLT 3.0 cases the gate passes) and, when asked for,
  `ccl-xslt30-full` (the rest of the XSLT 3.0 suite: three of its 14,600
  cases differ, each by running past the per-case time limit). A host
  with no Clozure CL skips them by name. Clozure CL runs the suites
  several times slower than SBCL. Its own implementation-specific code is
  in the same host layer as SBCL's, `src/host/`, one backend each; what
  differs between the two, and why, is in
  [`data/host-differences.sexp`](data/host-differences.sexp).

  **A compiler defect this library avoids.** Clozure CL's compiler, on
  ARM64 and x86-64, compiles one shape of code wrongly: a store into a
  specialised array whose value is itself the value of another such
  store, as in `(setf (aref w 0) (setf (aref v 0) x))`. This library's
  code is written so that it never takes that shape, and loading it
  changes nothing in Clozure CL's compiler. For users who want the fix in their own
  image, the optional system `cl-xml-vocabularies/ccl-store-patch` applies
  the one-line source fix to the running compiler when it is loaded
  explicitly, before the code that needs it is compiled; nothing loads it
  otherwise. The fix will be offered to Clozure CL.

  **The ephemeral collector.** Clozure CL kernels without a fix made on
  master in November 2026, 1.14 among them, can corrupt a key-weak hash
  table that one thread writes while other threads allocate. Where the
  running kernel is not known to carry that fix, the engine turns Clozure
  CL's ephemeral (generational) garbage collector off when it makes its
  first such table, so every collection is a full one. On master
  a150bf4b, or a release after 1.14, the collector is left on. One line
  says which, the first time. `CCL_KERNEL_WEAK_FIX=1` in the environment
  tells the engine that a kernel it does not recognise carries the fix
  (one you rebuilt with it, say); `0` tells it the kernel does not.
- **Quicklisp, at its 2026-01-01 dist**, for the third-party libraries
  (alexandria, cl-ppcre, cxml, fxml, ironclad and others). The release of
  each that the gate runs against is pinned in
  [`data/quicklisp-pin.sexp`](data/quicklisp-pin.sexp).
- **Six libraries by the same maintainer that are not in Quicklisp**, each
  its own repository beside this one under the same home, named as its
  system: `heddle` (the regular-expression engine; every XPath-level
  system needs it), `cl-xml-xmlns` (the namespace registry; every system
  needs it), and `cl-xmlns-svg`, `cl-xmlns-mathml`, `cl-xmlns-xhtml5` and
  `cl-xmlns-xlink` (only `cl-xml-vocabularies/all` needs them). The commit
  of each that the gate runs against is pinned in
  [`data/dependency-pins.sexp`](data/dependency-pins.sexp). The home is
  written in one place, the `:homepage` of
  [`cl-xml-vocabularies.asd`](cl-xml-vocabularies.asd); step 2 reads it
  from there.
- **Not needed unless you load the contrib systems.** The four systems
  of `cl-xml-vocabularies-contrib.asd` are
  `cl-xml-vocabularies-contrib/clos-navigator`,
  `cl-xml-vocabularies-contrib/transforms`,
  `cl-xml-vocabularies-contrib/form-schema` and
  `cl-xml-vocabularies-contrib/web`. The first two need `lwcells`, another
  author's library (Qiantan Hong's), licensed **GPLv3+** and not part of
  this repository; this repository's MIT licence does not cover it. The
  other two do not need it. lwcells is in Ultralisp: with Ultralisp's dist
  added to Quicklisp
  (`(ql-dist:install-dist "http://dist.ultralisp.org/" :prompt nil)`),
  `(ql:quickload "cl-xml-vocabularies-contrib/clos-navigator")` installs
  it in the same step. It is in no Quicklisp dist: with Quicklisp alone,
  clone it into `~/quicklisp/local-projects/` from its author's
  repository, `https://github.com/kchanqvq/lwcells`, at commit
  `e7446ac146a31b630e74c9bce7dab34b50cc333d`, the one the gate runs
  against; it needs Quicklisp's `named-closure` and
  `damn-fast-stable-priority-queue`. What you distribute with lwcells in
  it is under its GPLv3+ terms.

### Steps

1. **Quicklisp, at the pinned dist.** A plain
   `(quicklisp-quickstart:install)` takes Quicklisp's newest dist, not the
   one the gate runs against; name the pinned dist's `distinfo.txt`
   instead. The third command asks you to press Enter.

   ```bash
   curl -O https://beta.quicklisp.org/quicklisp.lisp
   sbcl --non-interactive --load quicklisp.lisp \
        --eval '(quicklisp-quickstart:install :dist-url "http://beta.quicklisp.org/dist/quicklisp/2026-01-01/distinfo.txt")'
   sbcl --non-interactive --load ~/quicklisp/setup.lisp --eval '(ql:add-to-init-file)'
   ```

   `(ql:update-dist "quicklisp")` and `(ql:update-all-dists)` move
   Quicklisp to its newest dist, off the pin; leave them be.
2. **This repository and the six libraries** in
   `~/quicklisp/local-projects/`, where Quicklisp finds them. Clone this
   repository there as `cl-xml-vocabularies` (put its URL, the one you are
   reading this at, for `REPOSITORY-URL`); its script
   [`tools/bootstrap.sh`](tools/bootstrap.sh) clones the six:

   ```bash
   cd ~/quicklisp/local-projects
   git clone REPOSITORY-URL cl-xml-vocabularies
   sh cl-xml-vocabularies/tools/bootstrap.sh
   ```

   The script takes each library at the commit
   [`data/published-siblings.txt`](data/published-siblings.txt) names, which
   holds the same source files as the one the gate runs against. It
   overwrites nothing: if any of the six is already there it names it and
   clones none; move that one aside and run the script again. If your Quicklisp is elsewhere, give the script its
   `local-projects` directory as an argument.

   To clone them by hand instead, each at its newest commit, run this in
   place of the script. It reads the home from this repository's `.asd`:

   ```bash
   cd ~/quicklisp/local-projects
   home=$(sed -n 's|^ *:homepage "\(.*\)/cl-xml-vocabularies"$|\1|p' cl-xml-vocabularies/cl-xml-vocabularies.asd)
   for s in heddle cl-xml-xmlns cl-xmlns-svg cl-xmlns-mathml cl-xmlns-xhtml5 cl-xmlns-xlink; do
     git clone "$home/$s" "$s"
   done
   ```
3. **Load:**

   ```bash
   sbcl --non-interactive --eval '(ql:quickload :cl-xml-vocabularies/impl)'
   ```

   Quicklisp fetches the releases the engine needs, each one
   [`data/quicklisp-pin.sexp`](data/quicklisp-pin.sexp) names (41 of
   them), and the first load compiles the engine; later loads read the
   compiled files. On a 24-core x86-64 Linux host the first load took 52
   seconds (2026-12-02).

On Clozure CL, type the same forms at its prompt in place of the `sbcl`
command lines: `(load "quicklisp.lisp")` and the `install` form of step 1,
then `(load "~/quicklisp/setup.lisp")` and `(ql:add-to-init-file)`; step 2
as written; then `(ql:quickload :cl-xml-vocabularies/impl)`.

## Usage

At an SBCL prompt (`sbcl`) or a Clozure CL one, after the install:

```lisp
(ql:quickload :cl-xml-vocabularies/impl)

(cl-xml-vocabularies/xslt:transform-string
  "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'>
     <xsl:template match='/'><out><xsl:value-of select='count(//i)'/></out></xsl:template>
   </xsl:stylesheet>"
  "<d><i/><i/></d>")
;; => "<?xml version=\"1.0\" encoding=\"UTF-8\"?><out>2</out>"
```

The root system `cl-xml-vocabularies` is only the namespace vocabulary
packages; `cl-xml-vocabularies/impl` is the engine. Parsing once and
transforming many times, large documents and the transform's keyword
arguments are in [`docs/usage.md`](docs/usage.md); every system is listed
in [`docs/systems.md`](docs/systems.md).

### CLI

`tools/build-cli.sh` saves the engine as a standalone binary,
`bin/cl-xslt`, whose flags follow Saxon's (`-xsl:` `-s:` `-o:` `-it:`
`-im:`); `bin/cl-xslt --help` lists the rest. From the repository:

```bash
cd ~/quicklisp/local-projects/cl-xml-vocabularies
tools/build-cli.sh
printf '%s\n' '<xsl:stylesheet xmlns:xsl="http://www.w3.org/1999/XSL/Transform" version="3.0">' \
  '<xsl:template match="/"><out><xsl:value-of select="count(//i)"/></out></xsl:template>' \
  '</xsl:stylesheet>' > count.xsl
printf '%s\n' '<d><i/><i/></d>' > in.xml
bin/cl-xslt -xsl:count.xsl -s:in.xml -o:out.xml
cat out.xml
```

`out.xml` then holds `<?xml version="1.0" encoding="UTF-8"?><out>2</out>`.

## Conformance, measured

From the newest gate run the tree records: commit `575d76a7`, 2026-12-02,
SBCL 2.6.9. Each number is read from that run's results
stream, not written by hand; [`docs/release-scorecard.md`](docs/release-scorecard.md)
has every suite, the stream's SHA-256 and how the page is made.

The gate holds every known failure by name or under a per-set ceiling, so
it passes while they stand and a new failure turns it red:

| the gate | pass | fail | skip | booked |
|---|---:|---:|---:|---:|
| every suite, check by check | 466,668 | 0 | 8,043 | 584 |
| `qt3-implemented` (QT3's XPath band) | 25,538 | 0 | 3,822 | — |
| `qt3-xquery-band-booked` (QT3's XQuery band) | 5,760 | 0 | 163 | 3 |
| `qt4-gate` (QT4: XPath and XQuery 4.0 drafts) | 48,177 | 0 | 1,660 | 320 |

The four W3C test corpora case by case. A corpus row counts each case
once, whatever suites ran it (the bands above are the suites that run a
corpus's cases at one version, so they do not add up to it); a case fails
when it failed in every suite that ran it, and the gate holds each such
failure by name or under a ceiling; not run is what the gate declines,
case by case with the reason, in
[`docs/declined-features.md`](docs/declined-features.md):

| corpus | cases | pass | fail | not run |
|---|---:|---:|---:|---:|
| QT3 (XPath and XQuery 3.1) | 31,821 | 31,505 | 5 | 311 |
| QT4 (XPath and XQuery 4.0 drafts) | 50,156 | 48,246 | 324 | 1,586 |
| XSLT 3.0 | 11,720 | 11,505 | 38 | 177 |
| XSLT 4.0 (draft) | 13,793 | 13,339 | 243 | 211 |

### When the engine knows an answer may be wrong

Most known failures are errors, so you see them. In 66 of the records above
the engine gave a result and it is known to be the wrong one. Six causes of
such answers are announced where a run meets them, in a **conformance
notice**. `cl-xslt` writes each as one line on standard error:

```
cl-xslt: conformance notice opaque-base-uri (spec:fn-40#func-resolve-uri) at book.xsl: a reference was resolved against …
```

A notice never changes the result or the exit status, so a pipeline that reads
standard output and the exit status is unaffected. `--no-notices` drops them;
`--strict-conformance` makes one an error, with no result and exit status 1.
In Lisp, `cl-xml-vocabularies/dom:call-collecting-conformance-notices` calls a
function and returns its notices, then its values
([`docs/usage.md`](docs/usage.md#conformance-notices)).

**A run with no notice is not proved right.** The six causes account for 10
of the 66 records. The other 56 come with nothing, and the gate holds that
number as a ceiling that only falls
([`test/cause-classes.lisp`](test/cause-classes.lisp)). One passing case has a
notice, because its result does not show what went wrong.

The same page counts the other upstream suites the gate runs: the W3C XML
Conformance Test Suite, the RDF 1.1 syntaxes, SPARQL 1.1, James Clark's
RELAX NG suites, ISO Schematron, XLink, XPointer, XInclude, XForms 1.1 and
SCXML 1.0. How to run the gate yourself, and where each corpus comes from:
[`docs/testing.md`](docs/testing.md).

## Performance, measured

The headline figure is the **precompiled** run: the stylesheet compiled once
beforehand, then the source parsed, transformed and serialised. It is set
beside the Rust port's parse, transform and serialise, with the cold run
(compile included) and a recompile after a small edit in the same table, in
[`docs/performance.md`](docs/performance.md), each figure naming the machine it
was measured on. The precompiled run has so far been measured on an x86-64
Linux machine only (2026-12-06: per case, 0.756 of the cold time, geometric
mean over 111 cases); on the Apple silicon Mac below it is not yet measured.
The same page gives the memory a document and a query take, the heap to size
for, and the in-memory tree's limits.

<!-- performance -->
Measured on one machine, an Apple silicon Mac, 18 cores, 48 GiB, macOS 27.0.1, over the
93 cases of Saxonica's XT-Speedo benchmark (pinned in
[`data/corpora.sexp`](data/corpora.sexp)) that this engine, its Rust port,
Saxon-HE 13.0 on OpenJDK 27.0.1 and SaxonC-HE 12.9 all ran correctly. At
commit `19663355f` (2026-12-03) this engine's time end to end — compile, parse,
transform, serialise — was 1.229 times Saxon-HE 13.0's (this engine
slower), as the geometric mean of the per-case ratios, best of 5 runs each;
in the same run SaxonC-HE 12.9 took 1.264 times Saxon-HE 13.0's
time. Of the 130 cases this engine fails 21 and answers 2 wrongly; 15
use the XSLT 3.0 drafts' map syntax, which it declines
([`docs/declined-features.md`](docs/declined-features.md)) and Saxon-HE 13.0
refuses too. The numbers are written from the run's table,
[`data/xt-speedo-run.tsv`](data/xt-speedo-run.tsv), by
[`tools/readme-performance.lisp`](tools/readme-performance.lisp). The
harness that runs every engine is not in this tree;
[`tools/xt-speedo.lisp`](tools/xt-speedo.lisp) runs this engine's side.
<!-- /performance -->

## Not supported

- **Lisp implementations other than SBCL and Clozure CL**, SBCL versions
  other than 2.6.9 without a check, and Clozure CL versions other than
  1.14 and master a150bf4b (above).
- **The full gate on Windows, and a prebuilt Windows binary.** Windows is
  supported from source ([`WINDOWS-INSTALL.md`](WINDOWS-INSTALL.md)):
  on x86-64 the engine and every system load on SBCL 2.5.11 to 2.6.11, and
  the Windows parity gate (the W3C suites and nine engine suites, each case
  compared with Linux) is a landing stage where a Windows host is
  available; ARM64 Windows was measured once, on SBCL 2.6.11. The full
  gate runs on arm64 macOS and x86-64 Linux only, and no prebuilt SBCL
  core or executable is offered for Windows.
- **XQuery and XPath Full Text, the Static Typing Feature**, and the other
  features the gate declines, each with its reason:
  [`docs/compatibility-matrix.md`](docs/compatibility-matrix.md) (feature
  by feature; [`docs/declined-features.md`](docs/declined-features.md)
  counts the cases).
- **The streaming feature claim.** Streamed processing itself is
  supported and runs: most of the XSLT 3.0 suite's streaming cases take
  the streamed route. What is not claimed is XSLT 3.0's streaming
  *feature*, which promises bounded memory for every guaranteed-streamable
  construct: some streaming cases still read the whole document into
  memory, so `xsl:supports-streaming` answers "no"
  ([`docs/status.md`](docs/status.md) counts them).
- **Untrusted input by default.** The engine is not hardened for untrusted
  stylesheets, queries or documents by default. A host that runs them can
  opt into the **transform-untrusted profile**,
  `cl-xml-vocabularies/fn:with-transform-untrusted-profile`, which closes
  file, network and environment access, turns dynamic evaluation off and
  arms an evaluation quota for one call: see [`SECURITY.md`](SECURITY.md).
- **The implementation layer's old names.** The system
  `cl-xml-vocabularies/sbcl`, the package nickname
  `CL-XML-VOCABULARIES/SBCL` and the local nickname `sbcl` in the engine's
  packages were an alias for one release (0.1.0) and are gone in 0.2.0.
  Depend on `cl-xml-vocabularies/host` and write `host:NAME` or
  `cl-xml-vocabularies/host:NAME`.

## Extensions

The engine adds one thing to the W3C languages: the CL-qualified name test
`pkg::sym`, in `code-query` (XPath over Common Lisp source) only. Its
rules: [`docs/extensions.md`](docs/extensions.md).

## Documentation

- [`docs/usage.md`](docs/usage.md) — how to parse, transform, query and
  run the CLI, with the transform's keyword arguments.
- [`docs/systems.md`](docs/systems.md) — every ASDF system and the source
  layout.
- [`docs/testing.md`](docs/testing.md) — the gate, the test corpora and
  how to run them.
- [`docs/status.md`](docs/status.md) — what is not done yet, measured.
- [`docs/performance.md`](docs/performance.md) — run time, memory per
  document and per query, sizing a heap, and the in-memory tree's limits.
- [`docs/release-scorecard.md`](docs/release-scorecard.md),
  [`docs/compatibility-matrix.md`](docs/compatibility-matrix.md) — the
  numbers above, suite by suite, and what is declined.
- [`docs/techniques/`](docs/techniques/README.md) — the techniques the engine
  rests on: the prior art, the code and the measurement for each.
- [`docs/how-this-is-built.md`](docs/how-this-is-built.md) — the way of
  working.

## Maintainers

David Hart (`david@afluentlife.com`).

## Contributing

Issues are welcome: a bug report is most useful with a minimal failing
case (the stylesheet or query, the input, the expected and the actual
output, your SBCL version and platform). Pull requests are not accepted for
now ([`CONTRIBUTING.md`](CONTRIBUTING.md) says why). Security problems are
not reported in public ([`SECURITY.md`](SECURITY.md)).

## License

MIT © 2026 David Hart — see [`LICENSE`](LICENSE). Third-party material
carried in the tree (W3C, OASIS and IETF specifications, Unicode data, W3C
schemas, ISO Schematron schemas, three third-party test suites) keeps its
own licence: see [`NOTICE`](NOTICE).

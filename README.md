# cl-xml-vocabularies

XPath, XSLT and XQuery in Common Lisp, with XML Schema, RELAX NG, Schematron, RDF and SPARQL, tested on W3C suites

An XML processing stack for SBCL: an XML reader, XPath 3.1 and the 4.0
drafts, XSLT 3.0 and the 4.0 draft, XQuery 3.1 and XQueryX, XML Schema 1.1
types, RELAX NG, ISO Schematron, XLink, XPointer, XInclude, RDF 1.1 and
SPARQL 1.1. XML namespaces map to Lisp packages and schema types to CLOS
classes.

Its newest recorded gate run, at commit `e269c077`, passed 454,019 checks
and failed none, with 588 known failures booked by name; among them,
31,505 of the 31,821 cases of W3C's XPath and XQuery 3.1 test suite pass
([Conformance, measured](#conformance-measured)).

MIT licence ([`LICENSE`](LICENSE)); third-party material in the tree keeps
its own licence ([`NOTICE`](NOTICE)). After the [install](#install), one
line loads the engine:

```lisp
(ql:quickload :cl-xml-vocabularies/impl)
```

## Table of Contents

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

## Background

One maintainer builds this engine with AI coding agents
working in parallel; every change lands through one gate, a script that
runs the W3C test suites and the project's own checks and must report
`STATUS: GREEN`. [`docs/how-this-is-built.md`](docs/how-this-is-built.md)
describes that way of working, what each part of it has cost and where
each has failed.

Comments and documents cite the project's process records, where each
change was planned, measured and falsified. Those records are not
published: a citation names the record behind a change, not a page you
can open.

## Install

You need SBCL 2.6.9, git and curl. Nothing else is assumed: the steps
below start from an empty home directory.

### Dependencies

- **SBCL only, 2.6.9 exactly.** The code uses SBCL extensions directly
  (`sb-ext`, `sb-unicode`, `sb-thread`, `sb-concurrency`, `sb-introspect`,
  `sb-md5`, `sb-mop`) and the systems `:require` SBCL contribs
  unconditionally; other implementations are not supported. The release
  is built and gated on SBCL 2.6.9 (arm64 macOS and x86-64 Linux). The
  reason it is pinned: besides the exported extensions above, `src/`
  reaches into SBCL internals that SBCL does not promise to keep between
  releases (names in `sb-kernel`, `sb-impl`, `sb-vm`, `sb-int` and
  `sb-unix`, for example array storage, raw float bits, float trap modes,
  the control stack, system calls and function encapsulation), and some
  behaviour differs by platform (on arm64 the float-mode switch compiles
  inline; on x86-64 it is a call). A newer SBCL will usually work, but an
  upgrade is a change to check, not a given: load the systems, then run
  the whole gate ([`docs/testing.md`](docs/testing.md)) on each platform
  before relying on it.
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
- **Not needed unless you load the contrib systems**
  (`cl-xml-vocabularies/clos-navigator` and `/transforms`, defined in
  `cl-xml-vocabularies-contrib.asd`): `lwcells`, another author's library
  (Qiantan Hong's), licensed **GPLv3+**, in no Quicklisp dist and not part
  of this repository; this repository's MIT licence does not cover it. Get
  it from its author's repository, `https://github.com/kchanqvq/lwcells`,
  at commit `e7446ac146a31b630e74c9bce7dab34b50cc333d`, the one the gate
  runs against; it needs Quicklisp's `named-closure` and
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
   reading this at, for `REPOSITORY-URL`); the next line reads the home
   from its `.asd`, and the loop clones each library from that home by
   its system's name:

   ```bash
   cd ~/quicklisp/local-projects
   git clone REPOSITORY-URL cl-xml-vocabularies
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

## Usage

At an SBCL prompt (`sbcl`), after the install:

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

From the newest gate run the tree records: commit `e269c077`, 2026-11-29,
SBCL 2.6.9. Each number is read from that run's results
stream, not written by hand; [`docs/release-scorecard.md`](docs/release-scorecard.md)
has every suite, the stream's SHA-256 and how the page is made.

The gate holds every known failure by name or under a per-set ceiling, so
it passes while they stand and a new failure turns it red:

| the gate | pass | fail | skip | booked |
|---|---:|---:|---:|---:|
| every suite, check by check | 454,019 | 0 | 8,032 | 588 |
| `qt3-implemented` (QT3's XPath band) | 25,538 | 0 | 3,822 | — |
| `qt3-xquery-band-booked` (QT3's XQuery band) | 5,760 | 0 | 163 | 3 |
| `qt4-gate` (QT4: XPath and XQuery 4.0 drafts) | 48,178 | 0 | 1,660 | 319 |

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
| QT4 (XPath and XQuery 4.0 drafts) | 50,156 | 48,247 | 323 | 1,586 |
| XSLT 3.0 | 11,720 | 11,512 | 31 | 177 |
| XSLT 4.0 (draft) | 13,793 | 13,334 | 248 | 211 |

The same page counts the other upstream suites the gate runs: the W3C XML
Conformance Test Suite, the RDF 1.1 syntaxes, SPARQL 1.1, James Clark's
RELAX NG suites, ISO Schematron, XLink, XPointer, XInclude, XForms 1.1 and
SCXML 1.0. How to run the gate yourself, and where each corpus comes from:
[`docs/testing.md`](docs/testing.md).

## Performance, measured

Measured on one machine, an Apple M5 Max (macOS 27.0.1), over the
89 cases of Saxonica's XT-Speedo benchmark (pinned in
[`data/corpora.sexp`](data/corpora.sexp)) that this engine, Saxon-HE 13.0
on OpenJDK 27.0.1 and SaxonC-HE 12.9.0 all ran correctly. At commit
`00fa49b6` (2026-12-01) this engine's time end to end — compile, parse,
transform, serialise — was 1.247 times Saxon-HE 13.0's (this engine
slower), as the geometric mean of the per-case ratios, best of 5 runs each
(internal record plan-0644, internal record plan-0686); SaxonC-HE's ratio at that commit is not quoted
here. It has not been measured at a later commit. The harness that
runs every engine is not in this tree (plan-0705);
[`tools/xt-speedo.lisp`](tools/xt-speedo.lisp) runs this
engine's side.

## Not supported

- **Lisp implementations other than SBCL**, and SBCL versions other than
  2.6.9 without a check (above).
- **Windows.** The gate runs on arm64 macOS and x86-64 Linux only.
- **XQuery and XPath Full Text, the Static Typing Feature**, and the other
  features the gate declines, each with its reason:
  [`docs/compatibility-matrix.md`](docs/compatibility-matrix.md) (feature
  by feature; [`docs/declined-features.md`](docs/declined-features.md)
  counts the cases).
- **Streaming as XSLT 3.0 defines it.** `xsl:supports-streaming` answers
  "no": the streamed route runs, but some of the XSLT 3.0 suite's
  streaming cases still read the whole document into memory
  ([`docs/status.md`](docs/status.md) counts them).
- **Untrusted input.** The engine is not hardened for untrusted
  stylesheets, queries or documents: see [`SECURITY.md`](SECURITY.md).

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
- [`docs/release-scorecard.md`](docs/release-scorecard.md),
  [`docs/compatibility-matrix.md`](docs/compatibility-matrix.md) — the
  numbers above, suite by suite, and what is declined.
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

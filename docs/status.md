# What is not done

The engine's open edges, each with the number that measures it. README's
[Not supported](../README.md#not-supported) list is the short form.

## Streaming: `xsl:supports-streaming` answers "no"

XSLT 3.0 §27.5 makes the streaming feature a claim about memory. The
streamed route exists and runs the XSLT 3.0 suite's streaming cases, but
the claim is withheld until it is true (decided 2026-10-21; it answered
"yes" from 2026-10-06). `test/streaming-census.sexp` measures those cases;
its `:summary` at 2026-12-02: 2,900 cases in 103 sets, 2,896 pass, 2,609
take the streamed route, and 194 still read the whole document into
memory. The gate holds that last number as a ratchet. The plan and its steps are
`docs/backlog/full-streaming.xhtml`.

## Declined features

XQuery and XPath Full Text and the Static Typing Feature are not claimed;
[compatibility-matrix.md](compatibility-matrix.md) lists every declined
feature and gap with the decision behind it, and
[declined-features.md](declined-features.md) the cases, cause by cause.

## Hardening for untrusted input

Partial: see [SECURITY.md](../SECURITY.md) and
`docs/backlog/security-hardening.xhtml`. Do not run untrusted stylesheets
or queries against data you care about.

## SPARQL 1.1

Manifest cases still fail or error, under the ceilings of
`*manifest-ceilings*` (`test/sparql-dawg/manifest.lisp`).

## Portability

SBCL only (README's [Dependencies](../README.md#dependencies) says why
2.6.9), on arm64 macOS and x86-64 Linux, the two platforms the gate runs
on.

The open work is tracked as notes in `docs/backlog/` (one XHTML file per
item, with a `status`), and the conformance causes in the gap report.

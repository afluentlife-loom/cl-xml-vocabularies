# The serialiser — scope for the last STP/fxml job in XSLT

<!-- audience: contributor -->

**Status:** SCOPED, 2026-08-19. Nothing built. The chain this scopes
(`src/xslt/serializer/`) and the `xslt-stp` system that kept it were
retired with the STP result sink by internal record of 2026-12-06 (decision of 2026-12-06, 2026-12-06).
**Context:** stp-removal-2026-08 (narrative), tools/dependency-guard.lisp

## Where this sits

After the sink moved to `xslt-stp` and the drivers moved to the
navigator, `/xslt` reaches cxml-stp for ONE reason: the serialiser.
`src/xslt/serializer/` is 810 lines composed as fxml `sax-proxy`
subclasses chained between `stp:serialize` upstream and fxml's
character-stream-sink downstream. It consumes an `stp:document`, so
`serialize-result` MATERIALISES a piece result to STP whenever it
must reach the chain, and `xsl:result-document`'s `builder-finish`
does the same. This is the fxml removal, named separate from the arc's
first day; it is also the STP removal's last increment, because the
materialisation is the last `piece-materialize-stp` caller.

## Measured: what actually reaches the proxy chain

Instrumented `serialize-piece-result` (fast path) against
`piece-materialize-stp` (fallback) and `builder-finish`:

    XT-Speedo, 130 cases     fast 107   materialised 0   result-doc 0
    real workload, VOL01/04  fast   2   materialised 0   result-doc 0
    XSLT30 gate (1,134)      fast   4   materialised 0   result-doc 0
                             (the driver compares TREES; it barely
                              serialises at all)

**Nothing on the corpora we run reaches the proxy chain.** The piece
serialiser (`piece-to-xml-octets`, 808 lines, no dependencies) already
handles xml / text / html / xhtml, indent, cdata-section-elements,
DOCTYPE, standalone, include-content-type — and per the piece-output-
spec suite's own header, four of its thirteen recorded divergences are
cases where the INCUMBENT proxy serialiser is wrong, arbitrated
against SaxonC-HE. The piece serialiser is not a subset of the chain;
on those four it is the better one.

## What the chain is still the ONLY route to

`piece-serialisable-p` refuses exactly one thing: **character maps**
(`xsl:character-map` / `use-character-maps`). Its own comment says why
— they are declared in the STYLESHEET, so they are not expressible
through an interface that takes only the output spec, "a shape problem
rather than a missing feature".

How real is it? 55 stylesheets in XSLT30TS use `use-character-maps`;
42 declare `xsl:character-map`. Zero in XT-Speedo, zero in the real
workload. So: spec-mandated, conformance-visible, absent from every
production workload we have.

And `xsl:result-document`: its `builder-finish` materialises to STP
unconditionally, even when the secondary's spec is within
`piece-to-xml-octets`' reach — a leftover, not a requirement.

## The three shapes, and the recommendation

**(a) Character maps into the piece serialiser; delete the chain.**
Add a `:character-maps` argument (an alist of char → replacement,
resolved by the CALLER from the stylesheet — the "shape problem" is
solved by resolving before the call, which `serialize-result` already
has the stylesheet in hand to do). Then `piece-serialisable-p` is
always T, `serialize-result` never materialises, `builder-finish` on a
secondary result answers the piece document, and the 810-line chain
plus `finish-wrapped-document`, `result-is-fragment-p`,
`piece-materialize-stp` and `xslt-stp`'s reason to exist all go. The
dependency-guard's xslt and xquery lines come ON.

Cost: the character-map rule is ~30 lines in the piece serialiser's
text and attribute-value emitters (a per-character substitution table
consulted at the same points escaping is decided; the spec's rule that
mapped characters are NOT then escaped is the one subtlety). Plus a
differential: run the 55 character-map stylesheets through both
serialisers before deleting the chain, and record any divergence with
its direction, as the piece-output-spec suite already does for the
other thirteen.

Risk: the chain's OTHER proxies (meta-injector, html-raw-text,
empty-element, cdata) encode rules the piece serialiser reimplemented
separately. The four-of-thirteen finding says the reimplementation is
at least as good; the differential says whether it is complete.

**(b) Re-target the proxy chain at piece records** — a SAX driver over
the piece document feeding the existing proxies. Keeps every rule
as-is. But it keeps fxml as the terminal sink and the proxy classes as
the composition model, so it removes STP and NOT fxml. Half the job,
and it is the half that does not flip the guard on its own.

**(c) Sinks all the way down** — the serialiser as an event SINK
(`%sink-*` methods that write octets), the shape `backlog_stream_sink`
wants: first byte before the transform finishes, no result tree per
request. The RIGHT long-term shape and the reason the sink protocol
exists. But it is a new serialiser, not a port, and it needs the
character-map / cdata / doctype rules re-expressed against a stream of
events rather than a finished tree — which for DOCTYPE and the html
meta-injector means lookahead or buffering. Larger than (a); worth
doing AFTER (a) has made the chain deletable, when the piece
serialiser's rules can be lifted into sink methods one at a time with
a differential each.

**Recommend (a), then (c).** (a) is one feature plus a differential
and it retires 810 lines, the last materialisation, and both guard
lines. (c) is the destination and becomes cheap once (a) has left one
serialiser to lift from instead of two to reconcile.

## Basis for the cost prediction

(a) ~30 lines feature + ~60 lines differential harness (the piece-
output-spec harness exists to extend) + deletions. Basis: counted —
the fallback condition is one predicate, the missing feature is one
substitution rule, the corpus of affected stylesheets is 55 files on
disk. Not recollection.

## What is deliberately not in scope

The `xinclude` module (30 STP refs, uncalled, untested) and the RDF/
SPARQL/XQuery constructors are separate; the constructed-node
representation (docs/constructed-nodes-spec.md) is separate. This is
the serialiser only.

## Known limit: the STP tree's writer (internal record of 2026-11-12, decision of 2026-11-12)

An STP tree serialized through the optional `xslt-stp` system is written
by fxml's character-stream sink, a dependency's writer, not by
piece-xml or the octet sink. It does not follow the rules the engine's
own writers keep (internal record of 2026-11-11's cells, `internal record docs/investigations/plan-0193/`):
#x7F-#x9F, NEL among them, are written literally in text and attributes
under 1.0 and 1.1 where Serialization 3.1 §5 (spec:ser-31#xml-output)
requires references (measured on the Apple M5 Max machine, internal record of 2026-11-11 S1). Nor does
anything there make internal record of 2026-11-12's refusals — SERE0006 for a 1.1 comment
or PI holding a C1 control, a CR in a CDATA section written as a
reference — since nothing of ours is in that path (not measured: the
optional system was not loaded for internal record of 2026-11-12). David's decision of 2026-11-12
(2026-11-12): a known limit, recorded here, no code. Nothing in the
default graph loads `xslt-stp`; a repair is a proxy in front of the
fxml sink, or option (c) above, which retires the sink.

;;;; data/declined-features.sexp — why each cause a corpus driver skips a case
;;;; under is what it is: the DECLARATION the declined-features query joins to a
;;;; results stream's skip rows (tools/declined-features.lisp; internal record of 2026-11-27 (c),
;;;; David 2026-11-27: `be able to enumerate unsupported features').
;;;;
;;;; One entry per CAUSE (test/cause-classes.lisp's CASE-CAUSE second value, the
;;;; stream's cause=), or per (CAUSE . FEATURE) where one cause holds several
;;;; declined features. KIND is what the skip is:
;;;;   :declined-feature    an optional feature or extension the engine does not take
;;;;   :other-version       a case written for another version of a spec
;;;;   :another-processor   a case for a processor WITHOUT a feature this one has, or
;;;;                        with another implementation-defined choice
;;;;   :environment         what the gate's host does not provide
;;;;   :harness-scope       the gate's own choice of what to run
;;;;   :route               not a decline: a case one suite skips because another suite
;;;;                        of the same gate runs it; :RAN-IN names the corpus whose run
;;;;                        takes it, and the query counts it as run there (internal record of 2026-11-28)
;;;;   :gap                 the engine cannot do what the case asks
;;;; VERDICT: :principled (a spec option, version or choice taken on purpose),
;;;; :harness (a choice about the gate, not the engine), or :gap. BY: the
;;;; decision or record that declined it. A cause the stream holds and this file
;;;; does not name is a finding of the declined-features suite.
(
 (:cause "unsupported-feature-declined" :feature "staticTyping"
  :kind :declined-feature :verdict :principled
  :by "docs/static-typing-scope.md option A (2026-08-31): the Static Typing Feature is optional (XPath 3.1 §4.1) and not claimed")
 (:cause "unsupported-feature-declined" :feature "fullText"
  :kind :declined-feature :verdict :principled
  :by "decision of 2026-11-09 (internal record of 2026-11-15 D2): XQuery and XPath Full Text 3.0 is not claimed")
 (:cause "entailment-regimes-not-claimed"
  :kind :declined-feature :verdict :principled
  :by "decision of 2026-12-07 (internal record of 2026-12-08): SPARQL 1.1 Entailment Regimes' OWL 2 Direct, OWL 2 RDF-Based and RIF regimes are not claimed; sparql11/entailment's 28 cases naming only them (24 OWL, 4 RIF) are booked failures, +BOOKED-CASE-CAUSES+")
 (:cause "optional-extension/not-loaded"
  :kind :declined-feature :verdict :principled
  :by "intel-ex E4 (2026-10-23): EXPath Binary and File are optional systems, out of the core figure when not loaded")
 (:cause "other-spec-version"
  :kind :other-version :verdict :principled
  :by "QT3-CASE-APPLICABILITY's spec reading (2026-10-08) and SPEC-VALUE-APPLIES-P (the XSLT catalogue schema: a case for another version is another processor's); sized by internal record of 2026-11-27 (b)")
 (:cause "another-processors-case"
  :kind :another-processor :verdict :principled
  :by "decisions of 2026-11-23, 2026-11-23, 2026-11-24 (internal record of 2026-11-23, internal record of 2026-11-23): a case for a processor without schema awareness, XSD 1.1 or a revalidation mode")
 (:cause "another-processors-case/xsd-1.0"
  :kind :another-processor :verdict :principled
  :by "decision of 2026-11-23 (internal record of 2026-11-23; decision of 2026-11-12, internal record of 2026-11-12): a case pinned to XML Schema 1.0, where the engine implements XML Schema 1.1")
 (:cause "case-for-processor-without-feature"
  :kind :another-processor :verdict :principled
  :by "the catalogues' satisfied=\"false\" (QT3-CASE-APPLICABILITY 2026-10-08; the XSLT driver's TEST-DEPENDENCIES-OK-P): a case for a processor that lacks a feature this one has")
 (:cause "implementation-defined-choice"
  :kind :another-processor :verdict :principled
  :by "the XSLT driver's +ENGINE-YEAR-COMPONENT-VALUES+, +ENGINE-DEFAULT-HTML-VERSION+ and highest package version (XSLT 3.0 §3.5.2): another implementation-defined choice than this engine's")
 (:cause "no-network"
  :kind :environment :verdict :harness
  :by "decision of 2026-11-27 (internal record of 2026-11-27): a case retrieving a body no suite ships, skipped by name under the network mock (NETWORK-MOCK-UNSHIPPED), no capture; every remote_http case was declined from G2 (2026-10-10) until then")
 (:cause "unicode-version"
  :kind :environment :verdict :principled
  :by "decision of 2026-12-04 (David, 2026-12-04): the engine carries Unicode 15.1 only, beside seven versions up to 9.0 it ships for the cases that name one; these cases name 6.1, 15.0, 16.0, 17.0 or 18.0, and stay skipped though the two at 6.1 and 15.0 (format-integer-101, re01112) would pass at 15.1 (internal record of 2026-12-04 F8)")
 (:cause "unicode-tier-2-cost"
  :kind :harness-scope :verdict :harness
  :by "internal record of 2026-11-09 review H6, internal record of 2026-11-13 (decision of 2026-11-09): unicode-90 runs in the occasional tier, for its cost")
 (:cause "route/xquery-band"
  :kind :route :verdict :harness :ran-in "qt3"
  :by "decision of 2026-11-27 (internal record of 2026-11-28; xquery-band-not-gated until then): an XQuery-only case outside the main pass's XQuery band (*QT3-XQUERY-BAND-SETS*), run in the same gate by qt3-xquery-band-booked or qt3-misc-band (internal record of 2026-11-27 F2; 3,668 of 3,668 at internal record of 2026-11-28's base)")
 (:cause "route/qt3-bands"
  :kind :route :verdict :harness :ran-in "qt3"
  :by "decision of 2026-11-27 (internal record of 2026-11-28): a 3.1-only QT4 case that is a QT3 case too (test/qt4-31-band-twins.sexp), which qt4-31-band skips because a QT3 band runs it in the same gate: counted once, by QT3")
 (:cause "kept-out"
  :kind :harness-scope :verdict :harness
  :by "David's D14 (DQ4, 2026-10-15): app-Demos itunes, for its allocation")
 (:cause "unicode-version-contradicted"
  :kind :harness-scope :verdict :harness
  :by "internal record of 2026-12-04: QT3's fn-lower-case-19 and fn-upper-case-19 name Unicode 7.0 and expect Unicode 6's mapping; QT4 corrected its copies and runs them (+QT3-UNICODE-VERSION-CONTRADICTED+)")
 (:cause "assertion-parses-empty-result"
  :kind :harness-scope :verdict :harness
  :by "internal record of 2026-12-04: QT3's fn-transform-43 parses every result document as XML, the principal one too, which is an XML declaration alone; QT4 corrected its copy, which passes")
 (:cause "fully-normalized"
  :kind :gap :verdict :gap
  :by "+SKIP-REASON-CAUSES+: a normalization form the engine does not implement")
 (:cause "fn-transform-xslt-feature"
  :kind :gap :verdict :gap
  :by "+FEATURE-CAUSES+: declined with no written reason (+AMBIGUOUS-FOR-DAVID+)")
 ;; the per-set gap causes (CAUSE :PER-SET in +SKIP-REASON-CAUSES+): matched as a prefix
 (:cause "assertion/" :prefix t
  :kind :gap :verdict :gap
  :by "+SKIP-REASON-CAUSES+ (afl-tog T1): an assertion the driver cannot judge, one cause per set")
 (:cause "parse/" :prefix t
  :kind :gap :verdict :gap
  :by "+SKIP-REASON-CAUSES+ (afl-tog T1; recorded by internal record of 2026-11-27, decision of 2026-11-27): the parser refused a case no front end then read")
 (:cause "translation/" :prefix t
  :kind :gap :verdict :gap
  :by "+SKIP-REASON-CAUSES+ (afl-tog T1): a translator refused the case")
 (:cause "unimplemented/" :prefix t
  :kind :gap :verdict :gap
  :by "+SKIP-REASON-CAUSES+: the XSLT driver's unimplemented reasons, one cause per set"))

;;;; data/gate-readers.sexp — which blocking-gate suites read a path class
;;;; (tools/gate-readers.lisp; internal record of 2026-12-15). tools/land.sh runs exactly a row's
;;;; suites on X when a documentation fix after a green gate changes only paths
;;;; in its rows (a TARGETED re-gate, tools/land-regate.sh); a path in no row
;;;; needs a full gate. Rows are tried in order, the first whose PATTERN matches
;;;; wins: `**' any run of characters, `*' any run without a `/'. A row names
;;;; EVERY blocking suite that reads any file it matches: tools/gate-readers.lisp
;;;; CHECK holds it to data/gate-readers-evidence.sexp, an instrumented run's
;;;; reads (every file each suite opened or listed, the loads' reads apart), and
;;;; fails on a suite reading a file whose row does not name it. Lisp files are
;;;; never mapped (the gate-inert judge's); data/, specs/, test/ and tools/ are
;;;; not mapped: their files are suites' inputs and expectations, and some are
;;;; read while the image loads.
(:classes
 (("README.md"
   :suites ("dependency-pins" "release-scorecard" "spec-links")
   :why "release-scorecard reads its shape, numbers, examples and links; dependency-pins its development pin and dependence pointer; spec-links its citations")
  ("CONTRIBUTING.md"
   :suites ("release-scorecard")
   :why "the onboarding cells")
  ("docs/investigations/*.xml"
   :suites ("conformance-catalogue" "decisions-register" "engine-host-requests" "ontology-freshness"
            "register-render" "release-scorecard" "reltable-complete" "spec-queries")
   :why "the records: their full text, heads, reasons and opened dates")
  ("docs/investigations/**"
   :suites ("conformance-catalogue" "decisions-register" "discipline-guards" "engine-gap-regressions"
            "engine-host-requests" "hostile-input-corpus" "implicit-timezone-doors" "ontology-freshness" "register-render"
            "release-scorecard" "reltable-complete" "spec-queries" "xforms")
   :why "the records' instruments, runs and censuses, some named by suites (implicit-timezone-doors: internal record of 2026-12-15's cells; hostile-input-corpus: internal record of 2026-12-16's booked cells)")
  ("docs/decisions/**"
   :suites ("decisions-register" "ontology-freshness" "register-render" "reltable-complete" "spec-links"
            "spec-test-edges")
   :why "the decisions register and its pages")
  ("docs/view/**"
   :suites ("ontology-freshness" "reltable-complete" "spec-links")
   :why "the generated view: walked for markers and citations")
  ("docs/history/**"
   :suites ("ontology-freshness" "reltable-complete" "spec-links")
   :why "walked for markers and citations")
  ("docs/techniques/**"
   :suites ("ontology-freshness" "release-scorecard" "reltable-complete" "spec-links")
   :why "the onboarding cells read them")
  ("docs/declined-features.md"
   :suites ("declined-features" "ontology-freshness" "release-scorecard" "reltable-complete" "spec-links")
   :why "declined-features judges it against the corpus runs' skips: alone it judges nothing, so tools/land-regate.sh refuses and the fix takes the full gate")
  ("docs/*.md"
   :suites ("conformance-catalogue" "decisions-register" "dependency-pins"
            "dynamism-census" "iri" "ontology-freshness" "release-scorecard" "reltable-complete"
            "spec-links" "specials-census")
   :why "the published pages, several checked against what generates them")
  ("docs/**"
   :suites ("conformance-catalogue" "decisions-register" "dependency-pins"
            "discipline-guards" "dynamism-census" "engine-gap-regressions" "engine-host-requests"
            "hostile-input-corpus" "implicit-timezone-doors" "iri" "ontology-freshness" "register-render" "release-scorecard" "reltable" "reltable-complete"
            "sbcl-architecture" "spec-links" "spec-queries" "spec-test-edges" "specials-census" "xforms"
            "xqueryx-tests")
   :why "everything else under docs/: the union of its readers")))

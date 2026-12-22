;;;; data/fixture-uri-sites.sexp — THE KEPT FIXTURE-URI SITES (internal record of 2026-12-17,
;;;; internal record of 2026-12-17 Q5): every row of tools/fixture-uri-sites.lisp's guarded
;;;; classes (uri-concat, native-href, uri-strip, tmp, name-compare) that the
;;;; one rule does not route, each NAMED with why. The guard
;;;; (test/discipline-guards.lisp, TEST-GUARD-FIXTURE-URI-SITES) fails a
;;;; guarded row this list does not name, and an entry here the tree no longer
;;;; has. A row is (CLASS FILE FORM TEXT REASON): its class, its file from the
;;;; root, its top-level form's name, the text of its string (`""' for a SUBSEQ
;;;; cut, which has none), as FIXTURE-URI-SITES:SITES writes them — never a
;;;; line. Two identical sites in one form are two entries.
;;;; At internal record of 2026-12-17: internal record of 2026-12-17's 34 kept rows less p502's two schemaLocations
;;;; (native-href), which the XSD layer now reads as file: URIs by the rule.
;;;; href-slot (311 rows) is advisory and not listed.
(:kept
  ((:name-compare "test/xqueryx-tests.lisp" "P643-CELL" "\"/pre/\""
    "a namestring searched for `/pre/', which SBCL for Windows also writes with `/' (internal record of 2026-12-17)")
   (:name-compare "tools/spec-code-conformance.lisp" "SOURCE-FILES" "\"/src/net/\""
    "a namestring searched for `/src/net/' to leave the network stack out of the W3C code census, which SBCL for Windows also writes with `/' (internal record of 2026-12-17)")
   (:tmp "test/xqueryx-tests.lisp" "TEST-XQUERY-READER-U2-ONE-OFFS" "\"/tmp/\""
    "a data value the engine is given, never a directory opened: a base directory and PGHOST (internal record of 2026-12-17)")
   (:tmp "test/xqueryx-tests.lisp" "TEST-XQUERY-READER-TOG4B-GRAPH-ORACLE" "\"/tmp\""
    "a data value the engine is given, never a directory opened: a base directory and PGHOST (internal record of 2026-12-17)")
   (:uri-concat "test/engine-gaps.lisp" "TEST-GAP162-XML-BASE-PERCENT-ENCODED" "\"<xsl:import xml:base='file://~a' href='lib.xsl'/>\""
    "the cell's subject is xml:base written as `file://' + a URI's path already percent-encoded by the rule ((subseq (path-to-file-uri …) 7)) (internal record of 2026-12-17)")
   (:uri-concat "test/engine-gaps.lisp" "TEST-GAP162-XML-BASE-PERCENT-ENCODED" "\"<xsl:import xml:base='file://~a' href='lib.xsl'/>\""
    "the cell's subject is xml:base written as `file://' + a URI's path already percent-encoded by the rule ((subseq (path-to-file-uri …) 7)) (internal record of 2026-12-17)")
   (:uri-concat "test/engine-gaps.lisp" "TEST-GAP162-XML-BASE-PERCENT-ENCODED" "\"<xsl:include xml:base='file://localhost~a' href='lib.xsl'/>\""
    "the cell's subject is xml:base written as `file://' + a URI's path already percent-encoded by the rule ((subseq (path-to-file-uri …) 7)) (internal record of 2026-12-17)")
   (:uri-concat "test/engine-gaps.lisp" "TEST-GAP161-MODULE-HREF-AS-FILE-URI" "\"file://localhost\""
    "an authority cell: its subject is the `localhost' authority; the path after it is the rule's (internal record of 2026-12-17)")
   (:uri-concat "test/engine-gaps.lisp" "TEST-PLAN-1124-FILE-AUTHORITY" "\"file://LOCALHOST~a\""
    "an authority cell: its subject is the `localhost' authority; the path after it is the rule's (internal record of 2026-12-17)")
   (:uri-concat "test/xqueryx-tests.lisp" "TEST-XQUERY-READER-E3-INCLUDE-FILE-URI" "\"file://localhost\""
    "an authority cell: its subject is the `localhost' authority; the path after it is the rule's (internal record of 2026-12-17)")
   (:uri-strip "test/ccl-qt3.lisp" "CHILD-SETS" ""
    "a 5- or 7-character prefix cut that is no file: URI's scheme (test/ccl-qt3.lisp, internal record of 2026-12-17)")
   (:uri-strip "test/ccl-smoke.lisp" "CHILD-ANSWERS" ""
    "a 5- or 7-character prefix cut that is no file: URI's scheme (test/ccl-smoke.lisp, internal record of 2026-12-17)")
   (:uri-strip "test/conformance-catalogue-tests.lisp" "CONFORMANCE-CATALOGUE-VERSION-SKIPS" ""
    "a 5- or 7-character prefix cut that is no file: URI's scheme (test/conformance-catalogue-tests.lisp, internal record of 2026-12-17)")
   (:uri-strip "test/conformance-catalogue-tests.lisp" "CONFORMANCE-CATALOGUE-VERSION-SKIPS" ""
    "a 5- or 7-character prefix cut that is no file: URI's scheme (test/conformance-catalogue-tests.lisp, internal record of 2026-12-17)")
   (:uri-strip "test/conformance-catalogue-tests.lisp" "CONFORMANCE-CATALOGUE-VERSION-SKIPS" ""
    "a 5- or 7-character prefix cut that is no file: URI's scheme (test/conformance-catalogue-tests.lisp, internal record of 2026-12-17)")
   (:uri-strip "test/engine-gaps.lisp" "TEST-GAP162-XML-BASE-PERCENT-ENCODED" ""
    "the rule's own path taken from PATH-TO-FILE-URI's URI, for an authority or xml:base cell (internal record of 2026-12-17)")
   (:uri-strip "test/engine-gaps.lisp" "TEST-GAP161-MODULE-HREF-AS-FILE-URI" ""
    "the rule's own path taken from PATH-TO-FILE-URI's URI, for an authority or xml:base cell (internal record of 2026-12-17)")
   (:uri-strip "test/engine-gaps.lisp" "TEST-GAP161-MODULE-HREF-AS-FILE-URI" ""
    "the rule's own path taken from PATH-TO-FILE-URI's URI, for an authority or xml:base cell (internal record of 2026-12-17)")
   (:uri-strip "test/engine-gaps.lisp" "TEST-PLAN-1124-FILE-AUTHORITY" ""
    "the rule's own path taken from PATH-TO-FILE-URI's URI, for an authority or xml:base cell (internal record of 2026-12-17)")
   (:uri-strip "test/engine-gaps.lisp" "TEST-PLAN-1124-FILE-AUTHORITY" ""
    "the rule's own path taken from PATH-TO-FILE-URI's URI, for an authority or xml:base cell (internal record of 2026-12-17)")
   (:uri-strip "test/engine-gaps.lisp" "TEST-PLAN-1124-FILE-AUTHORITY" ""
    "the rule's own path taken from PATH-TO-FILE-URI's URI, for an authority or xml:base cell (internal record of 2026-12-17)")
   (:uri-strip "test/engine-gaps.lisp" "TEST-PLAN-1124-EXPATH-FILE-AUTHORITY" ""
    "the rule's own path taken from PATH-TO-FILE-URI's URI, for an authority or xml:base cell (internal record of 2026-12-17)")
   (:uri-strip "test/gate-40.lisp" "GATE-40-COLLECT-DESCS" ""
    "a 5- or 7-character prefix cut that is no file: URI's scheme (test/gate-40.lisp, internal record of 2026-12-17)")
   (:uri-strip "test/release-scorecard-tests.lisp" "EXAMPLE-PROBLEMS" ""
    "a 5- or 7-character prefix cut that is no file: URI's scheme (test/release-scorecard-tests.lisp, internal record of 2026-12-17)")
   (:uri-strip "test/xqueryx-tests.lisp" "TEST-XQUERY-READER-E3-INCLUDE-FILE-URI" ""
    "the rule's own path taken from PATH-TO-FILE-URI's URI, for an authority or xml:base cell (internal record of 2026-12-17)")
   (:uri-strip "test/xqueryx-tests.lisp" "TEST-XQUERY-READER-E3-INCLUDE-FILE-URI" ""
    "the rule's own path taken from PATH-TO-FILE-URI's URI, for an authority or xml:base cell (internal record of 2026-12-17)")
   (:uri-strip "test/xqueryx-tests.lisp" "P643-CELL" ""
    "the rule's own path taken from PATH-TO-FILE-URI's URI, for an authority or xml:base cell (internal record of 2026-12-17)")
   (:uri-strip "test/xqueryx-tests.lisp" "TEST-PLAN-0665-WRITTEN-THEN-READ" "\"file://@DIR@\""
    "the template class: `file://@DIR@' filled with the directory's URI by the rule (internal record of 2026-12-17)")
   (:uri-strip "tools/conformance-catalogue.lisp" "PARSE-EXPECTED" ""
    "a 5- or 7-character prefix cut that is no file: URI's scheme (tools/conformance-catalogue.lisp, internal record of 2026-12-17)")
   (:uri-strip "tools/emit-qt3-cases.lisp" "XQUF-VIRTUAL-TEXT" "\"(?:file://)?(?:/private)?/tmp/[A-Za-z0-9._-]+/\""
    "a temporary-directory prefix taken out of a case's text before it is compared; nothing is opened (internal record of 2026-12-17)")
   (:uri-strip "tools/event-store.lisp" "PARSE-EVENTS-URI" ""
    "a 7-character cut of the event store's own `events:' scheme, no file: URI's (tools/event-store.lisp, internal record of 2026-12-17)")
   (:uri-strip "tools/landing-baseline.lisp" "LANDING-EVENTS" ""
    "a 5-character cut of a ledger row's `land-NAME' worktree name, no file: URI's scheme (tools/landing-baseline.lisp, internal record of 2026-12-17)")
   (:uri-strip "tools/layered-view.lisp" "INSTRUMENT-UNIT" ""
    "a 5- or 7-character prefix cut that is no file: URI's scheme (tools/layered-view.lisp, internal record of 2026-12-17)")
   (:uri-strip "tools/pg-env.lisp" "SETTINGS" ""
    "a 5- or 7-character prefix cut that is no file: URI's scheme (tools/pg-env.lisp, internal record of 2026-12-17)")
   (:uri-strip "tools/spec-continuity.lisp" "CITATION-CONTINUITY" ""
    "a 5- or 7-character prefix cut that is no file: URI's scheme (tools/spec-continuity.lisp, internal record of 2026-12-17)")))

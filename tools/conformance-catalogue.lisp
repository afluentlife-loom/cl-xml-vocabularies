;;;; tools/conformance-catalogue.lisp — the public conformance catalogue
;;;; (internal record of 2026-12-06; decisions of 2026-12-05, 2026-12-05, 2026-12-05 and 2026-12-05).
;;;;
;;;; WHY THIS FILE EXISTS. Census plans keep finding cases the W3C suites do
;;;; not test. Each used to pin them as Lisp gap tests no port could run.
;;;; Decision of 2026-12-05 makes their TEXT-DERIVED cells one conformance catalogue in
;;;; the W3C test-catalogue formats, so every harness that reads a W3C suite
;;;; reads it unchanged: the XSLT cases in xslt30-test's catalogue schema, the
;;;; XPath and XQuery cases in qt4tests'. It lives in the repository (decision
;;;; 1385), under data/conformance-catalogue/, which the public snapshot
;;;; ships (tools/public-snapshot.sh's NOT_PUBLISHED drops internal record docs/investigations/
;;;; but not data/), and the ports pin it as they pin the W3C corpora.
;;;;
;;;; THE INPUT. One candidates file per source plan, read in *SOURCES* order:
;;;;   :v2  internal record of 2026-12-06's seven fields
;;;;        (name, language, expected, anchors, source, support, note);
;;;;   :v1  the four-field files plans 0779, 0785 and 0780 wrote before the
;;;;        format (name, stylesheet or query, expected, anchor), read in
;;;;        place, their support tokens given by the source row (:EVERY-ROW
;;;;        for all its rows, :ROWS for named ones).
;;;; A later census plan writes a :v2 file and adds its row to *SOURCES*,
;;;; then re-runs (GENERATE). internal record of 2026-12-06 added plans 0767-0814: those in
;;;; four TAB fields read in place as :v1, the others rewritten as :v2 under
;;;; internal record of 2026-12-06/ (its instruments/convert.py);
;;;; :v2's `any-of' gives every conforming answer (decision of 2026-12-06). A source
;;;; row's :decided replaces a case's expected result where a later decision
;;;; made the row's own non-conforming (internal record of 2026-12-07: decision of 2026-12-07's XTSE0770),
;;;; and says so in the case's description ("replaced by a project decision:
;;;; RESULT" — the numbers stay here, never in the published catalogue,
;;;; decision of 2026-12-06; internal record of 2026-12-07); :any-of adds answers, never this. A source
;;;; row's :note-rewrite ((PREFIX FROM TO) ...) rewrites its cases' notes as
;;;; :rewrite does their source text: internal record of 2026-12-06's notes carry a decision number
;;;; the published catalogue does not (internal record of 2026-12-07), and its file stays as measured.
;;;;
;;;; THE OUTPUT. (GENERATE) rewrites data/conformance-catalogue/ whole:
;;;;   xslt/catalog.xml, xslt/PLAN/_PLAN-test-set.xml, one stylesheet a case
;;;;   (CASE.xsl) and the plan's support files beside them;
;;;;   qt/catalog.xml, qt/PLAN/PLAN.xml and the plan's support files.
;;;; Every test-case carries internal record of 2026-12-05's field, ccx:spec-anchor (one or more
;;;; spec:KEY#ID citations; ccx bound to +NAMESPACE+, a namespace of our own,
;;;; since neither W3C schema has the attribute), which
;;;; tools/spec-test-edges.lisp's :catalogue source reads; its description
;;;; begins with the plan that produced it. A case identical to an earlier
;;;; one (language, source, expected, support) is written once, the later
;;;; counted as a duplicate (CENSUS).
;;;;
;;;; USAGE (no engine needed; pure CL and UIOP):
;;;;   (load "tools/conformance-catalogue.lisp")
;;;;   (conformance-catalogue:generate)   ; => the census plist
;;;;   (conformance-catalogue:census)     ; per plan, per language, per anchor
;;;;
;;;; The gate label conformance-catalogue (test/conformance-catalogue-tests.lisp)
;;;; runs both catalogues through the existing drivers and judges them against
;;;; test/conformance-catalogue.sexp; tools/conformance-catalogue-doc.lisp
;;;; writes the documentation section of decision of 2026-12-05.

(defpackage #:conformance-catalogue
  (:use #:cl)
  (:export #:*sources* #:+namespace+ #:*catalogue-root* #:*repo* #:all-cases #:read-source
           #:generate #:census #:case-plan #:case-name #:case-language #:case-anchors
           #:case-expected #:case-kind #:qt-language-p))

(in-package #:conformance-catalogue)

(defparameter +namespace+ "urn:cl-xml-vocabularies:conformance-catalogue"
  "The namespace of the attributes the W3C catalogue schemas lack (ccx:):
   ccx:spec-anchor on a test-case.")

(defparameter +xslt-namespace+ "http://www.w3.org/2012/10/xslt-test-catalog"
  "xslt30-test's catalogue namespace.")

(defparameter +qt-namespace+ "http://www.w3.org/2010/09/qt-fots-catalog"
  "qt3tests' and qt4tests' catalogue namespace.")

(defparameter *catalogue-root* "data/conformance-catalogue/"
  "Where GENERATE writes the two catalogues, repository-relative.")

(defparameter *sources*
  '((:plan "plan-0761" :file "docs/investigations/plan-0792/candidates/plan-0761.txt" :created "2026-12-05")
    ;; decision of 2026-12-10 (internal record of 2026-12-10): a template parameter's default that does not
    ;; convert is the text's XTTE0590 (XSLT 3.0 §9.2.1 The Required Type of a
    ;; Parameter: the default "is used as the supplied value"), so the tpd-type
    ;; cells no longer accept XSLT 2.0's XTTE0600 too (decision of 2026-12-06 (a)'s any-of)
    (:plan "plan-0763" :file "docs/investigations/plan-0792/candidates/plan-0763.txt" :created "2026-12-05")
    (:plan "plan-0773" :file "docs/investigations/plan-0792/candidates/plan-0773.txt" :created "2026-12-05")
    (:plan "plan-0774" :file "docs/investigations/plan-0792/candidates/plan-0774.txt" :created "2026-12-05")
    (:plan "plan-0776" :file "docs/investigations/plan-0792/candidates/plan-0776.txt" :created "2026-12-05")
    (:plan "plan-0779" :file "docs/investigations/plan-0779/catalogue-candidates.txt" :dialect :v1
     :support "docs/investigations/plan-0792/candidates/plan-0779/" :created "2026-12-06")
    (:plan "plan-0780" :file "docs/investigations/plan-0792/candidates/plan-0780.txt" :dialect :v1 :created "2026-12-06"
     ;; the four d- cells are for a processor with xsl:evaluate disabled
     :rows (("plan-0780-d-no-fallback" "feature:!dynamic_evaluation")
            ("plan-0780-d-fallback" "feature:!dynamic_evaluation")
            ("plan-0780-d-try" "feature:!dynamic_evaluation")
            ("plan-0780-d-uninvoked" "feature:!dynamic_evaluation"))
     ;; b-absent asks that the static base URI is the stylesheet's own, which
     ;; the census named b-absent.xsl and the catalogue names after the case
     :rewrite (("plan-0780-b-absent" "''/b-absent.xsl''" "''/plan-0780-b-absent.xsl''"))
     ;; decision of 2026-12-06: a static expression's document is implementation-defined
     ;; (XSLT 3.0 §9.7 Static Expressions), so se-doc's fn:doc may fail
     ;; decision of 2026-12-10 (internal record of 2026-12-10): an undeclared variable in an xsl:evaluate
     ;; target is XTDE3160 alone (XSLT 3.0 §10.4 Dynamic XPath Evaluation),
     ;; so p-global-not-in-scope, p-local-not-in-scope and p-map-undeclared no
     ;; longer accept XPST0008 too (decision of 2026-12-06 (a)'s any-of, for 1329's hold)
     :any-of (("plan-0780-se-doc" "error FODC0002")))
    (:plan "plan-0781" :file "docs/investigations/plan-0792/candidates/plan-0781.txt" :created "2026-12-05")
    (:plan "plan-0785" :file "docs/investigations/plan-0785/catalogue-candidates.txt" :dialect :v1
     :support "docs/investigations/plan-0792/candidates/plan-0785/" :created "2026-12-06"
     ;; its queries do not catch: `E and the error code' is the error (its header)
     :e-errors t
     ;; its parse-html rows parse '<p>x</p>', which has no DOCTYPE: a parse
     ;; error (HTML Living Standard 13.2.6.4.1, the initial insertion mode), so
     ;; with fail-on-error true each side raises FODC0011 (spec:fn-40#func-parse-html,
     ;; fn:parse-html) and the row's `true' is not what the text gives; with a
     ;; DOCTYPE the input parses without error and the row tests what it meant,
     ;; the option's conversion
     :rewrite (("plan-0785-parse-html-" "'<p>x</p>'" "'<!DOCTYPE html><p>x</p>'"))
     ;; its census wrote three files at file:///CELLS/ (its header)
     :every-row ("doc:file:///CELLS/x.xml=x.xml" "text:file:///CELLS/t.txt=t.txt"
                 "text:file:///CELLS/j.json=j.json"))
    (:plan "plan-0786" :file "docs/investigations/plan-0792/candidates/plan-0786.txt" :created "2026-12-05")
    (:plan "plan-0787" :file "docs/investigations/plan-0792/candidates/plan-0787.txt" :created "2026-12-05")
    (:plan "plan-0788" :file "docs/investigations/plan-0792/candidates/plan-0788.txt" :created "2026-12-05")
    (:plan "plan-0789" :file "docs/investigations/plan-0792/candidates/plan-0789.txt" :created "2026-12-05")
    ;; internal record of 2026-12-06: the newer plans' files. Those read in place are :v1 (four
    ;; TAB fields); the others internal record of 2026-12-06's instruments/convert.py rewrote as :v2
    ;; under internal record of 2026-12-06/candidates/ (their counts: internal record of 2026-12-06/s1-census.txt)
    (:plan "plan-0767" :file "docs/investigations/plan-0818/candidates/plan-0767.txt" :created "2026-12-06")
    (:plan "plan-0777" :file "docs/investigations/plan-0777/catalogue-candidates.txt" :dialect :v1
     :support "docs/investigations/plan-0818/candidates/plan-0777/" :created "2026-12-06"
     ;; every stylesheet reads doc.xml beside it (its header) and asks a
     ;; streamability question (XSLT 3.0 §19): a streaming processor's case
     :every-row ("file:doc.xml" "feature:streaming"))
    (:plan "plan-0796" :file "docs/investigations/plan-0818/candidates/plan-0796.txt" :created "2026-12-06"
     ;; decision of 2026-12-07 (with 1698 and 1699), 2026-12-07, carried out by internal record of 2026-12-07: P's own q:f#1
     ;; beside Q's q:f#1, hidden in P (priv-*: private in Q, hidden by default; pub-*: public in
     ;; Q, accepted with visibility="hidden"), at the principal's precedence, is XTSE0770
     ;; (spec:xslt-30#err-XTSE0770, which names no "non-hidden"); the cells' value is no longer
     ;; conforming, so it is replaced, not joined by an any-of (internal record of 2026-12-07)
     :decided (("plan-0796-F-homonym-priv-pub" "error XTSE0770" "decisions of 2026-12-07, 2026-12-07, 2026-12-07")
               ("plan-0796-F-homonym-priv-nm" "error XTSE0770" "decisions of 2026-12-07, 2026-12-07, 2026-12-07")
               ("plan-0796-F-homonym-priv-inq" "error XTSE0770" "decisions of 2026-12-07, 2026-12-07, 2026-12-07")
               ("plan-0796-F-homonym-pub-pub" "error XTSE0770" "decisions of 2026-12-07, 2026-12-07")
               ("plan-0796-F-homonym-pub-nm" "error XTSE0770" "decisions of 2026-12-07, 2026-12-07")
               ("plan-0796-F-homonym-pub-inq" "error XTSE0770" "decisions of 2026-12-07, 2026-12-07")))
    (:plan "plan-0797" :file "docs/investigations/plan-0818/candidates/plan-0797.txt" :created "2026-12-06")
    (:plan "plan-0798" :file "docs/investigations/plan-0818/candidates/plan-0798.txt" :created "2026-12-06"
     ;; decision of 2026-12-07 (with 1698 and 1699), as internal record of 2026-12-06's: Q's abstract p:f, not accepted, is
     ;; hidden in P by default, so P's own p:f#1 beside it is XTSE0770 (internal record of 2026-12-07)
     :decided (("plan-0798-H-local-homonym-beside-unaccepted-abstract" "error XTSE0770"
                "decisions of 2026-12-07, 2026-12-07, 2026-12-07")))
    (:plan "plan-0799" :file "docs/investigations/plan-0799/catalogue-candidates.txt" :dialect :v1
     :created "2026-12-06")
    (:plan "plan-0802" :file "docs/investigations/plan-0802/catalogue-candidates.txt" :dialect :v1
     :support "docs/investigations/plan-0818/candidates/plan-0802/" :created "2026-12-06"
     ;; as internal record of 2026-12-06's (its header)
     :every-row ("file:doc.xml" "feature:streaming"))
    (:plan "plan-0804" :file "docs/investigations/plan-0818/candidates/plan-0804.txt" :created "2026-12-06"
     ;; its notes say "every conforming answer (decision of 2026-12-06)"; the published
     ;; catalogue names no decision (decision of 2026-12-06; internal record of 2026-12-07), the file stays as measured
     :note-rewrite (("" "(decision of 2026-12-06)" "(a project decision)"))
     ;; decision of 2026-12-10 (internal record of 2026-12-10): the tpd-type cells' parameter default that does
     ;; not convert is XTTE0590 (spec:xslt-30#parameter-type: the default "is used as
     ;; the supplied value"), not XSLT 2.0's XTTE0600, which the engine raised when
     ;; these were measured; each answer is otherwise the row's own
     :decided (("plan-0804-tpd-type-bare-noec-on" "error Q{http://www.w3.org/2005/xqt-errors}XTTE0590|Q{http://www.w3.org/2005/xqt-errors}XTMM9001" "decision of 2026-12-10")
               ("plan-0804-tpd-type-bare-noec-off" "any-of xml <r>a</r> OR error Q{http://www.w3.org/2005/xqt-errors}XTTE0590" "decision of 2026-12-10")
               ("plan-0804-tpd-type-bare-ec-on" "error Q{http://www.w3.org/2005/xqt-errors}XTTE0590|Q{urn:f}MINE" "decision of 2026-12-10")
               ("plan-0804-tpd-type-bare-ec-off" "any-of xml <r>a</r> OR error Q{http://www.w3.org/2005/xqt-errors}XTTE0590" "decision of 2026-12-10")
               ("plan-0804-tpd-type-out-noec-on" "any-of error Q{http://www.w3.org/2005/xqt-errors}XTTE0590 OR xml <r><c>err:XTMM9001</c></r>" "decision of 2026-12-10")
               ("plan-0804-tpd-type-out-noec-off" "any-of xml <r>a</r> OR error Q{http://www.w3.org/2005/xqt-errors}XTTE0590" "decision of 2026-12-10")
               ("plan-0804-tpd-type-out-ec-on" "any-of error Q{http://www.w3.org/2005/xqt-errors}XTTE0590 OR xml <r><c>f:MINE</c></r>" "decision of 2026-12-10")
               ("plan-0804-tpd-type-out-ec-off" "any-of xml <r>a</r> OR error Q{http://www.w3.org/2005/xqt-errors}XTTE0590" "decision of 2026-12-10")
               ("plan-0804-p0763-tpd-type-assert-tpl-out" "any-of error Q{http://www.w3.org/2005/xqt-errors}XTTE0590 OR xml <r><c>err:XTMM9001</c></r>" "decision of 2026-12-10")))
    (:plan "plan-0811" :file "docs/investigations/plan-0818/candidates/plan-0811.txt" :created "2026-12-06")
    (:plan "plan-0814" :file "docs/investigations/plan-0818/candidates/plan-0814.txt" :created "2026-12-06")
    ;; internal record of 2026-12-06: the i420 plans' files. 0821 and 0823 wrote v2 and are read in
    ;; place; the others internal record of 2026-12-06's instruments/convert.py rewrote as :v2 under
    ;; internal record of 2026-12-06/candidates/ (their counts: internal record of 2026-12-06/s2-census.txt)
    (:plan "plan-0816" :file "docs/investigations/plan-0831/candidates/plan-0816.txt" :created "2026-12-06")
    (:plan "plan-0817" :file "docs/investigations/plan-0831/candidates/plan-0817.txt" :created "2026-12-06")
    (:plan "plan-0821" :file "docs/investigations/plan-0821/catalogue-candidates.txt" :created "2026-12-06")
    (:plan "plan-0823" :file "docs/investigations/plan-0823/catalogue-candidates.txt" :created "2026-12-06")
    (:plan "plan-0824" :file "docs/investigations/plan-0831/candidates/plan-0824.txt" :created "2026-12-06")
    (:plan "plan-0825" :file "docs/investigations/plan-0831/candidates/plan-0825.txt" :created "2026-12-06")
    ;; internal record of 2026-12-08 (decision of 2026-12-06): internal record of 2026-12-07's h2 cells a W3C harness can express, SENR0001
    ;; at the principal result's top and the XTDE0420 controls, written as :v2 under
    ;; internal record of 2026-12-08/candidates/ from internal record of 2026-12-07's cells-0883.lisp (H2-CELLS, the 3.0 forms);
    ;; internal record of 2026-12-08 (decision of 2026-12-08) its ninth row, the control attr-in-element
    (:plan "plan-0883" :file "docs/investigations/plan-0895/candidates/plan-0883.txt" :created "2026-12-07")
    ;; internal record of 2026-12-08 (decision of 2026-12-06): five of internal record of 2026-12-08's x cells, SENR0001 at the principal
    ;; result's top, from internal record of 2026-12-08's x-cells.lisp; internal record of 2026-12-08 four more, in one file with
    ;; the five (a test set is keyed by its plan), under internal record of 2026-12-08/candidates/
    (:plan "plan-0891" :file "docs/investigations/plan-0895/candidates/plan-0891.txt" :created "2026-12-08")
    ;; internal record of 2026-12-08 (decision of 2026-12-07, internal record of 2026-12-07 F9): fn:document's loose second argument at 3.0,
    ;; XPTY0004, and the one-node control; each reads catalogue-candidates/ns.xml
    (:plan "plan-0902" :file "docs/investigations/plan-0902/catalogue-candidates.txt" :created "2026-12-08")
    ;; internal record of 2026-12-08 (decision of 2026-12-08, internal record of 2026-12-08 question 3): fn:document's $uri-sequence item at 3.0,
    ;; XPTY0004, and four controls; each reads catalogue-candidates/ns.xml (and u.xml)
    (:plan "plan-0906" :file "docs/investigations/plan-0906/catalogue-candidates.txt" :created "2026-12-08")
    ;; internal record of 2026-12-08 (decision of 2026-12-08, internal record of 2026-12-08 question 1): fn:document's second argument in XPath
    ;; 1.0 compatibility mode, XPTY0004 as at 3.0 but for the first-node rule; each takes
    ;; feature backwards_compatibility and reads catalogue-candidates/ns.xml
    (:plan "plan-0924" :file "docs/investigations/plan-0924/catalogue-candidates.txt" :created "2026-12-08")
    ;; internal record of 2026-12-08 (decisions of 2026-12-08, 2026-12-08): fn:document's options map refused XPTY0004 in a 3.0
    ;; region; malformed XML declarations, FODC0006 by fn:parse-xml and XTSE0165 as the
    ;; principal stylesheet module's; the fn:document cases read catalogue-candidates/ns.xml
    (:plan "plan-0937" :file "docs/investigations/plan-0937/catalogue-candidates.txt" :created "2026-12-08")
    ;; internal record of 2026-12-08 (decision of 2026-12-08, internal record of 2026-12-08 R4): internal record of 2026-12-08's is-id cells, every STREAMED row held
    ;; to its unstreamed twin (dtd 1 1, xml:id 1 1, no DTD 0 0) so a port that streams mirrors
    ;; them; each reads catalogue-candidates/dtd.xml, xid.xml or cdata.xml
    (:plan "plan-0970" :file "docs/investigations/plan-0970/catalogue-candidates.txt" :created "2026-12-08")
    ;; internal record of 2026-12-09 (decision of 2026-12-08, internal record of 2026-12-08 question 3): the catalogue's first xslt40 cases,
    ;; internal record of 2026-12-08's 4.0 cells (decisions of 2026-12-08, 2026-12-08): fn:document's options map read at 4.0, and
    ;; document($u, ()) refused XPTY0004 in a 1.0 region on the 4.0 processor; each reads
    ;; catalogue-candidates/ns.xml or ws.xml. Their 3.0 sides are internal record of 2026-12-08's and internal record of 2026-12-08's
    (:plan "plan-0951" :file "docs/investigations/plan-0951/catalogue-candidates.txt" :created "2026-12-09")
    ;; internal record of 2026-12-09 (decision of 2026-12-08): a number grouped under both its roundings — the
    ;; (R, D, F) pins under for-each-group, XQuery group by and fn:distinct-values,
    ;; for the Rust port's group_class and distinct_key to mirror
    (:plan "plan-0979" :file "docs/investigations/plan-0979/catalogue-candidates.txt" :created "2026-12-09")
    ;; internal record of 2026-12-09 (decision of 2026-12-09, internal record of 2026-12-09 question 2): group-adjacent compares with the
    ;; PRECEDING item's key (XSLT 3.0 14.1) — the four orders of the (R, D, F) triple where
    ;; that and the group's initial item disagree, exact, for the port's group_adjacent
    (:plan "plan-0982" :file "docs/investigations/plan-0982/catalogue-candidates.txt" :created "2026-12-09")
    ;; internal record of 2026-12-09 (decision of 2026-12-08, internal record of 2026-12-08 question 6): a SCHEMA-validated stream's xs:ID
    ;; attribute through every streamed copy, each STREAMED row held to its unstreamed twin
    ;; (is-id 1 1; the annotation where every constructor preserves), so a port that streams
    ;; mirrors them; each imports catalogue-candidates/id.xsd and reads v.xml
    (:plan "plan-0987" :file "docs/investigations/plan-0987/catalogue-candidates.txt" :created "2026-12-09")
    ;; internal record of 2026-12-09 (decision of 2026-12-09, internal record of 2026-12-09 question 1): internal record of 2026-12-09's 108 grouping cells at 4.0,
    ;; a GUARD beside internal record of 2026-12-09's and internal record of 2026-12-09's 3.0 rows — (R, D, F) pairwise unequal at 4.0,
    ;; so every group one item and distinct-values keeps all, exact; the streamed cells read
    ;; catalogue-candidates/<ORDER>.xml
    (:plan "plan-0993" :file "docs/investigations/plan-0993/catalogue-candidates.txt" :created "2026-12-09")
    ;; internal record of 2026-12-09 (decisions of 2026-12-09, 2026-12-09; internal record of 2026-12-09 questions 3, 4, 6): internal record of 2026-12-09's rows whose
    ;; annotation reader it withheld, FULL once the tree meets 25.4.1.1 — xsl:copy strip of the
    ;; element strips its contained attributes; the shallow-copy rule preserves (6.7.3)
    (:plan "plan-0992" :file "docs/investigations/plan-0992/catalogue-candidates.txt" :created "2026-12-09")
    ;; internal record plan-1001 (decision of 2026-12-09, internal record of 2026-12-09 question 1): the built-in shallow-copy rule's
    ;; ELEMENT copy is xs:anyType (6.7.3's xsl:copy validation="preserve"; 25.4.1.1) in a
    ;; schema-aware processor — internal record of 2026-12-09's 18 cells, the rule over the document, over r and
    ;; as the initial mode, strict / lax / unvalidated, each STREAMED row held to its
    ;; unstreamed twin; each imports catalogue-candidates/id.xsd and reads v.xml
    (:plan "plan-1001" :file "docs/investigations/plan-1001/catalogue-candidates.txt" :created "2026-12-09"))
  "The source plans, in the order their cases enter: each a plist (:PLAN
   name :FILE candidates file :DIALECT :v2 (default) or :v1 :SUPPORT
   directory of its support files :CREATED the plan record's opened date
   [:EVERY-ROW tokens every row takes] [:ROWS ((name token...)...) tokens of
   named rows] [:E-ERRORS T a :v1 query's bare ECODE is the error CODE]
   [:REWRITE ((name-prefix from to)...) text replaced in the rows so named,
   each with its reason beside it] [:ANY-OF ((name expected...)...) further
   conforming answers of the rows so named, in :v2's EXPECTED spelling, each
   with the decision that admits them beside it]). :SUPPORT defaults to the candidates file's stem as a
   directory beside it. internal record of 2026-12-06 is not here: none of its cells is a case
   (internal record of 2026-12-06/candidates/plan-0791.census.txt).")

(defvar *repo* nil
  "The repository REPO-PATH reads and writes under, as a directory pathname;
   NIL for the image's own cl-xml-vocabularies system.")

(defun repo-path (rel)
  "REL, a repository-relative path, as a pathname: under *REPO* when it is
   bound (a tree other than the image's own cl-xml-vocabularies), else the
   system's source directory."
  (merge-pathnames rel (or *repo* (asdf:system-source-directory :cl-xml-vocabularies))))

(defun prefixp (prefix string)
  "Does STRING begin with PREFIX?"
  (and (>= (length string) (length prefix))
       (string= prefix string :end2 (length prefix))))

(defun words (string &optional (separator #\Space))
  "STRING's non-empty pieces between SEPARATORs."
  (remove "" (uiop:split-string string :separator (list separator)) :test #'string=))

(defun case-plan (c) (getf c :plan))

(defun case-name (c) (getf c :name))

(defun case-language (c) (getf c :language))

(defun case-anchors (c) (getf c :anchors))

(defun case-expected (c) (getf c :expected))

(defparameter +languages+ '("xslt30" "xslt40" "xquery31" "xquery40" "xpath31" "xpath40")
  "The languages FORMAT.txt's field 2 names (internal record of 2026-12-09, decision of 2026-12-08, added xslt40): a row
   naming another is refused (READ-SOURCE), never written as some other language's case.")

(defun check-language (language file line name)
  "Refuse case NAME (FILE's LINE) when its LANGUAGE is not one FORMAT.txt names (+LANGUAGES+;
   internal record of 2026-12-09): a row is never written as another language's case."
  (unless (member language +languages+ :test #'string=)
    (error "~A:~D: ~A's language ~A is not one FORMAT.txt names" file line name language)))

(defun xslt-spec-value (language)
  "The xslt30-test spec dependency an xslt LANGUAGE case is written with: XSLT40+ for xslt40
   (a 4.0 processor's case, internal record of 2026-12-09, decision of 2026-12-08; xslt40-test spells it so, <spec
   value=\"XSLT40+\"/>), XSLT30+ for xslt30."
  (if (string= language "xslt40") "XSLT40+" "XSLT30+"))

(defun qt-language-p (language)
  "Is LANGUAGE one of the qt4tests-format catalogue's (an XPath or XQuery
   case), not the XSLT one's?"
  (member language '("xquery31" "xquery40" "xpath31" "xpath40") :test #'string=))

(defun case-kind (c)
  "Which catalogue case C belongs to: :xslt or :qt."
  (if (qt-language-p (case-language c)) :qt :xslt))

(defun parse-expected (text language dialect &optional e-errors)
  "The EXPECTED field TEXT as (KIND . VALUE): (:error CODE...), (:xml S),
   (:string S), (:contains S), (:matches REGEX), (:no-error), (:true) or
   (:any-of EXPECTED...). DIALECT :v1 reads the older files' spellings:
   `ERR Q{uri}local' and `err CODE' an error (`error A or B' either, as
   internal record of 2026-12-06 writes it), `ok V' and a bare V the
   stylesheet's result as XML or the query's string value, `contains V',
   `result matching REGEX' and `a result (no error)' (internal record of 2026-12-06's); a
   query's bare `true' is (:true). :v2's `any-of A OR B...' is every
   conforming answer, each an EXPECTED of its own (internal record of 2026-12-06: decision
   1465). E-ERRORS (a source's :e-errors, for a file whose header says `E
   and the error code's local name' of a query that does not catch it)
   reads a bare ECODE as the error CODE."
  (let ((xslt (not (qt-language-p language))))
    (flet ((rest-of (prefix) (subseq text (length prefix))))
      (cond ((and e-errors (not xslt) (= (length text) 9) (char= (char text 0) #\E)
                  (every #'upper-case-p (subseq text 1 5)) (every #'digit-char-p (subseq text 5)))
             (list :error (subseq text 1)))
            ((and (not xslt) (string= text "true")) (list :true))
            ((and (eq dialect :v2) (prefixp "any-of " text))
             (cons :any-of (mapcar (lambda (alt) (parse-expected (string-trim " " alt) language dialect e-errors))
                                   (let ((alts '()) (start (length "any-of ")))
                                     (loop for at = (search " OR " text :start2 start)
                                           do (push (subseq text start (or at (length text))) alts)
                                           while at
                                           do (setf start (+ at (length " OR "))))
                                     (nreverse alts)))))
            ;; alternatives |-separated, or ` or ' as internal record of 2026-12-06's file spells them
            ((prefixp "error " text)
             (cons :error (mapcan (lambda (part) (words part #\|))
                                  (let ((codes '()) (start (length "error ")))
                                    (loop for at = (search " or " text :start2 start)
                                          do (push (subseq text start (or at (length text))) codes)
                                          while at
                                          do (setf start (+ at (length " or "))))
                                    (nreverse codes)))))
            ((prefixp "ERR " text) (list :error (rest-of "ERR ")))
            ((prefixp "err " text) (cons :error (words (rest-of "err ") #\|)))
            ((prefixp "contains " text) (list :contains (rest-of "contains ")))
            ((prefixp "matches " text) (list :matches (rest-of "matches ")))
            ((prefixp "result matching " text) (list :matches (rest-of "result matching ")))
            ((or (string= text "no-error") (string= text "a result (no error)")) (list :no-error))
            ((prefixp "xml " text) (list :xml (rest-of "xml ")))
            ((prefixp "string " text) (list :string (rest-of "string ")))
            ((and (eq dialect :v2) (string= text "string")) (list :string ""))
            ((and (eq dialect :v2) (string= text "true")) (list :true))
            ((eq dialect :v2) (error "an EXPECTED field FORMAT.txt does not name: ~S" text))
            ((prefixp "ok " text) (list (if xslt :xml :string) (rest-of "ok ")))
            (t (list (if xslt :xml :string) text))))))

(defun v1-language (name source)
  "A :v1 row's language: a stylesheet is xslt30; a query's version is its
   name's -xquery-4.0 / -xquery-3.1 (3.1 when it says neither)."
  (cond ((prefixp "<" (string-left-trim " " source)) "xslt30")
        ((search "-xquery-4.0" name) "xquery40")
        ((search "-xpath-4.0" name) "xpath40")
        ((search "-xpath-3.1" name) "xpath31")
        (t "xquery31")))

(defun rewritten (text rows name)
  "TEXT with each of ROWS, (PREFIX FROM TO), applied when NAME begins with PREFIX:
   every FROM replaced by TO — a source row's :REWRITE (the case's source text) or
   :NOTE-REWRITE (its description, internal record of 2026-12-07), so the candidates file stays as it
   was measured."
  (loop for (prefix from to) in rows
        when (prefixp prefix name)
          do (loop for at = (search from text) then (search from text :start2 (+ at (length to)))
                   while at
                   do (setf text (concatenate 'string (subseq text 0 at) to
                                              (subseq text (+ at (length from))))))
        finally (return text)))

(defun source-support-dir (source)
  "SOURCE's support directory, repository-relative: :SUPPORT, or the
   candidates file's stem as a directory beside it."
  (or (getf source :support)
      (let ((file (getf source :file)))
        (concatenate 'string (subseq file 0 (or (position #\. file :from-end t) (length file))) "/"))))

(defun read-source (source)
  "Every case SOURCE's candidates file gives, in file order, each a plist
   (:PLAN :NAME :LANGUAGE :EXPECTED :ANCHORS :SOURCE :SUPPORT :NOTE :CREATED
   :SUPPORT-DIR :LINE). A row whose field count its dialect does not have,
   or that names no anchor, is an error naming file and line."
  (let* ((file (getf source :file))
         (dialect (getf source :dialect :v2))
         (lines (uiop:read-file-lines (repo-path file) :external-format :utf-8)))
    (loop for line in lines
          for n from 1
          unless (or (zerop (length (string-trim '(#\Space #\Return) line)))
                     (char= (char line 0) #\#))
            collect
            (let* ((fields (uiop:split-string (string-right-trim '(#\Return) line) :separator '(#\Tab)))
                   (want (if (eq dialect :v1) 4 7)))
              (unless (= (length fields) want)
                (error "~A:~D: ~D fields, the ~(~A~) dialect has ~D" file n (length fields) dialect want))
              (destructuring-bind (name a b c &optional d e f) fields
                (let* ((language (if (eq dialect :v1) (v1-language name a) a))
                       (text (rewritten (if (eq dialect :v1) a d) (getf source :rewrite) name))
                       (anchors (words c))
                       (support (append (unless (or (null e) (string= e "-")) (words e))
                                        (getf source :every-row)
                                        (cdr (assoc name (getf source :rows) :test #'string=))))
                       ;; a decision's REPLACEMENT result (:DECIDED: name, expected in :v2's
                       ;; spelling, the decisions), where the row's own is no longer conforming
                       (decided (cdr (assoc name (getf source :decided) :test #'string=))))
                  (check-language language file n name)
                  (unless anchors (error "~A:~D: ~A names no anchor" file n name))
                  (dolist (a anchors)
                    (unless (and (prefixp "spec:" a) (find #\# a))
                      (error "~A:~D: ~A's anchor ~A is not spec:KEY#ID" file n name a)))
                  (list :plan (getf source :plan) :name name :language language
                        :expected (let ((own (if decided
                                                 (parse-expected (first decided) language :v2)
                                                 (parse-expected b language dialect (getf source :e-errors))))
                                        (more (cdr (assoc name (getf source :any-of) :test #'string=))))
                                    ;; a decision's further conforming answers
                                    ;; (:ANY-OF), each in :v2's spelling
                                    (if more
                                        (list* :any-of own
                                               (mapcar (lambda (alt) (parse-expected alt language :v2)) more))
                                        own))
                        :anchors anchors :source text :support support
                        :note (let ((own (rewritten (if (eq dialect :v1)
                                                        (format nil "~A's catalogue candidate ~A (~A)" (getf source :plan) name file)
                                                        f)
                                                    (getf source :note-rewrite) name)))
                                ;; the published catalogue names no decision (decisions of 2026-12-06,
                                ;; 1716): its numbers stay in *SOURCES* and the records; a
                                ;; note that carries one is rewritten (:NOTE-REWRITE, internal record of 2026-12-07)
                                (if decided
                                    (format nil "~A; replaced by a project decision: ~A" own (first decided))
                                    own))
                        :created (getf source :created)
                        :support-dir (source-support-dir source)
                        :line n)))))))

(defun all-cases (&optional (sources *sources*))
  "(VALUES CASES DUPLICATES): every case of SOURCES in order, a case
   identical to an earlier one (language, source, expected, support) left
   out of CASES and listed in DUPLICATES as (NAME . KEPT-NAME). Two cases of
   one name are an error.

   Unit: one entry of CASES is one test-case of the catalogue."
  (let ((seen (make-hash-table :test 'equal))
        (names (make-hash-table :test 'equal))
        (cases '()) (duplicates '()))
    (dolist (source sources)
      (dolist (c (read-source source))
        (let ((key (list (case-language c) (getf c :source) (case-expected c)
                         (getf c :support)
                         ;; support files are the plan's own: a case reading
                         ;; none is the same case whichever plan wrote it
                         (and (getf c :support) (getf c :support-dir)))))
          (when (gethash (case-name c) names)
            (error "two cases are named ~A (~A and ~A)" (case-name c)
                   (gethash (case-name c) names) (case-plan c)))
          (setf (gethash (case-name c) names) (case-plan c))
          (let ((kept (gethash key seen)))
            (if kept
                (push (cons (case-name c) kept) duplicates)
                (progn (setf (gethash key seen) (case-name c))
                       (push c cases)))))))
    (values (nreverse cases) (nreverse duplicates))))

(defun esc (string)
  "STRING escaped for XML text and double-quoted attribute values."
  (with-output-to-string (out)
    (loop for ch across string
          do (case ch
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (write-string "&quot;" out))
               (t (write-char ch out))))))

(defun regex-quote (string)
  "STRING as an XSD/XPath regular expression matching itself."
  (with-output-to-string (out)
    (loop for ch across string
          do (when (find ch "\\.^$*+?()[]{}|-") (write-char #\\ out))
             (write-char ch out))))

(defun tokens (c role)
  "The VALUEs of case C's support tokens ROLE:VALUE, in order."
  (let ((prefix (concatenate 'string role ":")))
    (loop for tok in (getf c :support)
          when (prefixp prefix tok) collect (subseq tok (length prefix)))))

(defun split-top-commas (string)
  "STRING split at the commas outside quotes and brackets (an initial
   function's params=XPATH,XPATH)."
  (let ((parts '()) (start 0) (depth 0) (quote-char nil))
    (loop for i from 0 below (length string)
          for ch = (char string i)
          do (cond (quote-char (when (char= ch quote-char) (setf quote-char nil)))
                   ((find ch "'\"") (setf quote-char ch))
                   ((find ch "([{") (incf depth))
                   ((find ch ")]}") (decf depth))
                   ((and (char= ch #\,) (zerop depth))
                    (push (subseq string start i) parts)
                    (setf start (1+ i)))))
    (push (subseq string start) parts)
    (remove "" (nreverse parts) :test #'string=)))

(defun package-identity (path)
  "(VALUES NAME VERSION) of the xsl:package at PATH: its start tag's name and
   package-version attributes (VERSION \"1\" when it has none, XSLT 3.0's
   default)."
  (let* ((text (uiop:read-file-string path :external-format :utf-8))
         (start (or (search "<xsl:package" text) (error "~A is not an xsl:package" path)))
         (end (position #\> text :start start))
         (tag (subseq text start end)))
    (flet ((attr (name)
             (let ((at (search (concatenate 'string " " name "=") tag)))
               (when at
                 (let* ((q (+ at (length name) 2))
                        (quote-char (char tag q))
                        (close (position quote-char tag :start (1+ q))))
                   (subseq tag (1+ q) close))))))
      (values (or (attr "name") (error "~A's xsl:package has no name" path))
              (or (attr "package-version") "1")))))

(defun result-xml (expected kind)
  "The <result> element's content for EXPECTED in the KIND (:xslt or :qt)
   catalogue: an error (a serialization error SE..., and in the QT
   catalogue a parameter document's XQST0115/XQST0119, as
   assert-serialization-error, as the W3C suites write it), alternatives
   under any-of, assert-xml, assert-string-value, serialization-matches
   (a value it contains, or a regular expression as given), no error (a
   negated error of any code), assert-true; (:any-of E...) every
   conforming answer under one any-of (internal record of 2026-12-06, decision of 2026-12-06)."
  (destructuring-bind (what &rest values) expected
    (flet ((one-error (code)
             ;; XQuery 3.1 §2.2.4 (XQuery 3.1): output:parameter-document is read
             ;; `If a processor is performing serialization', so its static errors
             ;; XQST0115 and XQST0119 are met by serializing the result, as a
             ;; serialization error is (the qt3 driver's own cell writes XQST0119
             ;; so)
             (if (or (prefixp "SE" code)
                     (and (eq kind :qt) (member code '("XQST0115" "XQST0119") :test #'string=)))
                 (format nil "<assert-serialization-error code=\"~A\"/>" (esc code))
                 (format nil "<error code=\"~A\"/>" (esc code)))))
      (ecase what
        (:any-of (format nil "<any-of>~{~A~}</any-of>"
                         (loop for alt in values
                               append (if (eq (first alt) :error)
                                          (mapcar #'one-error (rest alt))
                                          (list (result-xml alt kind))))))
        (:error (if (rest values)
                    (format nil "<any-of>~{~A~}</any-of>" (mapcar #'one-error values))
                    (one-error (first values))))
        (:xml (let ((v (first values)))
                (if (search "]]>" v)
                    (format nil "<assert-xml>~A</assert-xml>" (esc v))
                    (format nil "<assert-xml><![CDATA[~A]]></assert-xml>" v))))
        (:string (format nil "<assert-string-value>~A</assert-string-value>" (esc (first values))))
        (:contains (format nil "<serialization-matches>~A</serialization-matches>"
                           (esc (regex-quote (first values)))))
        (:matches (format nil "<serialization-matches>~A</serialization-matches>" (esc (first values))))
        (:no-error "<not><error code=\"*\"/></not>")
        (:true (if (eq kind :xslt)
                   "<assert-string-value>true</assert-string-value>"
                   "<assert-true/>"))))))

(defun case-head (c out)
  "Write case C's test-case start tag (its name and ccx:spec-anchor, ccx
   bound on the test-set), its
   description (the plan first) and its created element to OUT."
  (format out "  <test-case name=\"~A\" ccx:spec-anchor=\"~A\">~%"
          (esc (case-name c)) (esc (format nil "~{~A~^ ~}" (case-anchors c))))
  (let ((note (or (getf c :note) "")))
    (format out "    <description>~A</description>~%"
            (esc (if (prefixp (case-plan c) note) note (format nil "~A: ~A" (case-plan c) note)))))
  (format out "    <created by=\"~A\" on=\"~A\"/>~%" (esc (case-plan c)) (esc (getf c :created))))

(defun write-entry (entry out)
  "Write the xslt30-test entry point ENTRY names to OUT: NIL or
   template=NAME an initial-template (main by default); mode=NAME[;select=X]
   an initial-mode; function=EQNAME[;params=X,Y] an initial-function, a
   Q{uri}local name written with a prefix bound on the element, each param
   a param select."
  (let* ((parts (and entry (words entry #\;)))
         (head (or (first parts) "template=main"))
         (eq-at (position #\= head))
         (what (subseq head 0 eq-at))
         (name (subseq head (1+ eq-at)))
         (options (loop for p in (rest parts)
                        for at = (position #\= p)
                        collect (cons (subseq p 0 at) (subseq p (1+ at))))))
    (flet ((name-attr ()
             (if (prefixp "Q{" name)
                 (let ((close (position #\} name)))
                   (format nil "xmlns:ccf=\"~A\" name=\"ccf:~A\""
                           (esc (subseq name 2 close)) (esc (subseq name (1+ close)))))
                 (format nil "name=\"~A\"" (esc name)))))
      (cond ((string= what "template")
             (format out "      <initial-template ~A/>~%" (name-attr)))
            ((string= what "mode")
             (let ((select (cdr (assoc "select" options :test #'string=))))
               (format out "      <initial-mode ~A~@[ select=\"~A\"~]/>~%" (name-attr) (and select (esc select)))))
            ((string= what "function")
             (let ((params (let ((p (cdr (assoc "params" options :test #'string=))))
                             (and p (split-top-commas p)))))
               (if params
                   (format out "      <initial-function ~A>~%~{        <param select=\"~A\"/>~%~}      </initial-function>~%"
                           (name-attr) (mapcar #'esc params))
                   (format out "      <initial-function ~A/>~%" (name-attr)))))
            (t (error "an entry: token FORMAT.txt does not name: ~A" entry))))))

(defun write-xslt-case (c out set-dir)
  "Write case C to OUT as an xslt30-test test-case, and its stylesheet (or
   principal package) to SET-DIR/NAME.xsl. The entry point is template main
   unless an entry: token names another; the principal result is serialized
   (output serialize=yes) when the case asserts on its serialization."
  (let* ((file (format nil "~A.xsl" (case-name c)))
         (source (getf c :source))
         (principal-package (prefixp "<xsl:package" (string-left-trim " " source)))
         (support (repo-path (getf c :support-dir)))
         (sources (tokens c "source"))
         (packages (tokens c "package"))
         (schemas (tokens c "schema"))
         (features (tokens c "feature"))
         (entry (first (tokens c "entry")))
         (expected (case-expected c))
         (serialize (labels ((serialized-p (e)
                               (case (first e)
                                 ((:contains :matches) t)
                                 (:error (some (lambda (code) (prefixp "SE" code)) (rest e)))
                                 (:any-of (some #'serialized-p (rest e))))))
                      (serialized-p expected))))
    (with-open-file (s (merge-pathnames file set-dir) :direction :output :if-exists :supersede
                                                       :external-format :utf-8)
      (write-string source s)
      (terpri s))
    (case-head c out)
    (when (or sources packages schemas)
      (format out "    <environment>~%")
      ;; schema:REL (internal record of 2026-12-09, decision of 2026-12-09): the schema a validated principal
      ;; source is assessed against, as xslt30-test's environments spell it — the
      ;; harness validates that source, not the stylesheet (XSLT 3.0 3.15:
      ;; xsl:import-schema's components are available `before any source document
      ;; is available', and say nothing of how one is validated)
      (dolist (f schemas)
        (format out "      <schema role=\"source-reference\" file=\"~A\"/>~%" (esc f)))
      (dolist (f sources)
        ;; source-streaming:true and source-validation:strict|lax are the
        ;; source element's own streaming and validation attributes
        (format out "      <source role=\".\" file=\"~A\"~@[ streaming=\"~A\"~]~@[ validation=\"~A\"~]/>~%"
                (esc f) (first (tokens c "source-streaming")) (first (tokens c "source-validation"))))
      (dolist (p packages)
        (multiple-value-bind (name version) (package-identity (merge-pathnames p support))
          (format out "      <package role=\"secondary\" file=\"~A\" uri=\"~A\" package-version=\"~A\"/>~%"
                  (esc p) (esc name) (esc version))))
      (format out "    </environment>~%"))
    (format out "    <dependencies>~%      <spec value=\"~A\"/>~%" (xslt-spec-value (case-language c)))
    (dolist (f features)
      (cond ((member f '("enable_assertions") :test #'string=)
             ;; a dependency element of its own in xslt30-test's schema
             (format out "      <~A/>~%" f))
            ((member f '("!enable_assertions") :test #'string=)
             ;; the same element for a run with assertions disabled, as
             ;; xslt30-test's assert-007 writes it (internal record of 2026-12-06's cells)
             (format out "      <~A satisfied=\"false\"/>~%" (subseq f 1)))
            ((prefixp "!" f)
             (format out "      <feature value=\"~A\" satisfied=\"false\"/>~%" (esc (subseq f 1))))
            (t (format out "      <feature value=\"~A\"/>~%" (esc f)))))
    (format out "    </dependencies>~%    <test>~%")
    (if principal-package
        (format out "      <package role=\"principal\" file=\"~A\"/>~%" (esc file))
        (format out "      <stylesheet file=\"~A\"/>~%" (esc file)))
    (write-entry entry out)
    (when serialize (format out "      <output serialize=\"yes\"/>~%"))
    (format out "    </test>~%    <result>~%      ~A~%    </result>~%  </test-case>~%"
            (result-xml expected :xslt))))

(defun write-qt-case (c out)
  "Write case C to OUT as a qt4tests test-case: an inline environment for
   its source (role .), doc:URI=REL documents and text:URI=REL resources;
   its modules; a spec dependency naming exactly its version (XQ31, XP31) or
   that version and later (XQ40+, XP40+), so a 3.1 run and a 4.0 run each
   take their own; its features (schema_aware as qt4tests spells it:
   schemaImport and schemaValidation); the query inline."
  (flet ((split-uri (value)
           (let ((at (position #\= value :from-end t)))
             (values (subseq value 0 at) (subseq value (1+ at))))))
    (let ((sources (tokens c "source")) (docs (tokens c "doc")) (texts (tokens c "text")))
      (case-head c out)
      (when (or sources docs texts)
        (format out "    <environment>~%")
        (dolist (f sources) (format out "      <source role=\".\" file=\"~A\"/>~%" (esc f)))
        (dolist (d docs)
          (multiple-value-bind (uri file) (split-uri d)
            (format out "      <source uri=\"~A\" file=\"~A\"/>~%" (esc uri) (esc file))))
        (dolist (r texts)
          (multiple-value-bind (uri file) (split-uri r)
            (format out "      <resource uri=\"~A\" file=\"~A\" media-type=\"text/plain\"/>~%" (esc uri) (esc file))))
        (format out "    </environment>~%"))
      (dolist (m (tokens c "module"))
        (multiple-value-bind (uri file) (split-uri m)
          (format out "    <module uri=\"~A\" file=\"~A\"/>~%" (esc uri) (esc file))))
      (format out "    <dependency type=\"spec\" value=\"~A\"/>~%"
              (cdr (assoc (case-language c) '(("xquery31" . "XQ31") ("xquery40" . "XQ40+")
                                              ("xpath31" . "XP31") ("xpath40" . "XP40+"))
                          :test #'string=)))
      (dolist (f (tokens c "feature"))
        (dolist (name (if (string= f "schema_aware") '("schemaImport" "schemaValidation") (list f)))
          (if (prefixp "!" name)
              (format out "    <dependency type=\"feature\" value=\"~A\" satisfied=\"false\"/>~%" (esc (subseq name 1)))
              (format out "    <dependency type=\"feature\" value=\"~A\"/>~%" (esc name)))))
      (format out "    <test>~A</test>~%    <result>~%      ~A~%    </result>~%  </test-case>~%"
              (esc (getf c :source)) (result-xml (case-expected c) :qt)))))

(defun copy-support (support-dir set-dir)
  "Copy every file under SUPPORT-DIR (repository-relative; absent is
   nothing) to SET-DIR, keeping relative paths."
  (let ((from (repo-path support-dir)))
    (when (uiop:directory-exists-p from)
      (dolist (file (directory (merge-pathnames "**/*.*" from)))
        (unless (uiop:directory-pathname-p file)
          (let ((to (merge-pathnames (enough-namestring file from) set-dir)))
            (ensure-directories-exist to)
            (uiop:copy-file file to)))))))

(defun write-set (kind plan cases dir)
  "Write PLAN's CASES of catalogue KIND (:xslt or :qt) as one test set under
   DIR (the catalogue's directory), with the plan's support files; return
   the set file's path relative to DIR."
  (let* ((set-dir (merge-pathnames (format nil "~A/" plan) dir))
         (rel (if (eq kind :xslt) (format nil "~A/_~A-test-set.xml" plan plan) (format nil "~A/~A.xml" plan plan))))
    (ensure-directories-exist set-dir)
    (copy-support (getf (first cases) :support-dir) set-dir)
    (with-open-file (out (merge-pathnames rel dir) :direction :output :if-exists :supersede
                                                   :external-format :utf-8)
      (format out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
      (format out "<test-set xmlns=\"~A\" xmlns:ccx=\"~A\" name=\"~A\">~%"
              (if (eq kind :xslt) +xslt-namespace+ +qt-namespace+) +namespace+ plan)
      (format out "  <description>~A's text-derived cells (~D case~:P), from its census by internal record of 2026-12-06's candidates format; each case names the section that decides it in ccx:spec-anchor</description>~%"
              plan (length cases))
      (dolist (c cases)
        (if (eq kind :xslt) (write-xslt-case c out set-dir) (write-qt-case c out)))
      (format out "</test-set>~%"))
    rel))

(defun generate (&key (sources *sources*) (root *catalogue-root*) (dir (repo-path root)))
  "Rewrite ROOT (data/conformance-catalogue/), or the absolute directory
   DIR, whole from SOURCES: the XSLT catalogue xslt/catalog.xml and the
   XPath/XQuery catalogue qt/catalog.xml, one test set per plan in each that
   has cases of its kind. Returns CENSUS's plist. The label's FRESH cell
   writes into a scratch DIR and compares."
  (multiple-value-bind (cases duplicates) (all-cases sources)
    (progn
      (when (uiop:directory-exists-p dir)
        (uiop:delete-directory-tree dir :validate (lambda (p) (search "conformance-catalogue" (namestring p)))))
      (dolist (kind '(:xslt :qt))
        (let* ((kdir (merge-pathnames (if (eq kind :xslt) "xslt/" "qt/") dir))
               (sets (loop for source in sources
                           for plan = (getf source :plan)
                           for mine = (remove-if-not (lambda (c) (and (string= (case-plan c) plan)
                                                                      (eq (case-kind c) kind)))
                                                     cases)
                           when mine collect (cons plan (write-set kind plan mine kdir)))))
          (ensure-directories-exist kdir)
          (with-open-file (out (merge-pathnames "catalog.xml" kdir) :direction :output :if-exists :supersede
                                                                     :external-format :utf-8)
            (format out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%")
            (format out "<!-- The conformance catalogue's ~A cases: the census plans' cells~%     whose expected value their records derive from the specification text, in ~A's~%     catalogue schema. Each test-case's ccx:spec-anchor names the sections that decide it.~%     Written from the candidates files by tools/conformance-catalogue.lisp (GENERATE):~%     change a candidates file, not this one, and re-run it. -->~%"
                    (if (eq kind :xslt) "XSLT" "XPath and XQuery")
                    (if (eq kind :xslt) "xslt30-test" "qt4tests"))
            (if (eq kind :xslt)
                (format out "<catalog xmlns=\"~A\">~%" +xslt-namespace+)
                (format out "<catalog xmlns=\"~A\" test-suite=\"FOTS\" version=\"4.0\">~%  <environment name=\"empty\"/>~%" +qt-namespace+))
            (dolist (s sets)
              (format out "  <test-set name=\"~A\" file=\"~A\"/>~%" (car s) (cdr s)))
            (format out "</catalog>~%")))))
    (census :cases cases :duplicates duplicates :sources sources)))

(defun census (&key (sources *sources*) cases duplicates)
  "The catalogue's counts: (:CASES N :DUPLICATES N :PLANS ((PLAN :xslt N
   :qt N :duplicates N)...) :LANGUAGES ((LANGUAGE . N)...) :ANCHORS ((CITATION
   . N)...) most-cited first). CASES and DUPLICATES default to ALL-CASES' of
   SOURCES.

   Unit: one case is one test-case; an anchor counts once per case citing it."
  (unless cases (multiple-value-setq (cases duplicates) (all-cases sources)))
  (flet ((tally (key-fn list)
           (let ((h (make-hash-table :test 'equal)))
             (dolist (x list) (dolist (k (uiop:ensure-list (funcall key-fn x))) (incf (gethash k h 0))))
             (sort (loop for k being the hash-keys of h using (hash-value v) collect (cons k v))
                   (lambda (a b) (or (> (cdr a) (cdr b))
                                     (and (= (cdr a) (cdr b)) (string< (car a) (car b)))))))))
    (list :cases (length cases)
          :duplicates (length duplicates)
          :plans (loop for source in sources
                       for plan = (getf source :plan)
                       collect (list plan
                                     :xslt (count-if (lambda (c) (and (string= (case-plan c) plan) (eq (case-kind c) :xslt))) cases)
                                     :qt (count-if (lambda (c) (and (string= (case-plan c) plan) (eq (case-kind c) :qt))) cases)
                                     :duplicates (count-if (lambda (d) (prefixp plan (car d))) duplicates)))
          :languages (tally #'case-language cases)
          :anchors (tally #'case-anchors cases))))

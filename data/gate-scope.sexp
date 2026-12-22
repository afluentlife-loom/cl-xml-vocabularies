;;;; data/gate-scope.sexp — the SCOPED worker gate's selection rule, as data (internal record of 2026-12-18, David #60).
;;;; tools/gate-scope.lisp reads it; nothing in that file names a suite, a path or a form kind that
;;;; is not here. From a branch's diff against its base, the labels it can reach:
;;;;   changed file -> the labels whose run-all statement names it (the suite table, read from
;;;;   tools/verify-everything.lisp by code-query) -> its changed top-level forms -> the names they
;;;;   define -> cg:impact over the code graph, and the forms that MENTION a name (a special, a macro,
;;;;   #'fn in a table) -> the labels whose roots that set holds;
;;;;   a form of a :STRUCTURAL kind (or a kind not named in :PRECISE / :MENTIONED) -> every label
;;;;   whose systems' closure holds the file; in a file every label loads -> the full gate;
;;;;   a file that is no Lisp -> the Lisp forms that name it (path or file name) -> as above.
;;;; Plus, always, :ALWAYS and the land shard. Every row says why.
(:version 1

 ;; A change here selects the FULL gate: the gate itself, the suite table, the rule.
 :full-gate
 (("tools/verify-everything.lisp" "the gate itself and its suite table")
  ("tools/gate-shards.lisp" "the shard machinery the scoped gate runs under")
  ("data/gate-shards.sexp" "the suite partition: a label added, moved or removed")
  ("tools/gate-results.lisp" "the results stream every suite writes")
  ("tools/gate-roster.lisp" "the roster of suites a full gate expects")
  ("data/gate-roster.sexp" "the roster of suites a full gate expects")
  ("tools/gate-scope.lisp" "this rule's evaluator")
  ("data/gate-scope.sexp" "this rule"))

 ;; Labels selected by every scoped gate, with why. The cross-cutting guards and censuses: each
 ;; judges the whole tree, so no diff can rule it out. (The land shard's labels — generated
 ;; pages, crap ratchets, layered-view, investigation-records, commit-reasons ... — run in the
 ;; land shard, which a scoped gate always runs: :LAND T.)
 :always
 (("discipline-guards" "the discipline guards, the fixture-URI rule and the internal record of 2026-12-02 direct-load census: whole-tree guards")
  ("specials-census" "the specials census: every special in src/")
  ("name-lookups-resolve" "every find-symbol / intern in the tree resolves")
  ("dependency-pins" "the dependency pins and the SBCL-dependence census (data/sbcl-dependence.sexp)")
  ("dependency-guard" "the dependency graph's guard")
  ("external-programs" "every program the Lisp starts, declared (internal record of 2026-12-15)")
  ("perf-ratchet" "the perf ratchet")
  ("perf-ratchet-guard" "the perf ratchet's guard")
  ("gate-shards" "the partition covers every label")
  ("system-reloads" "no system reloads during the gate")
  ("optional-extensions-off" "the build without its optional extensions")
  ;; replay 1 (S2): a branch's new observation documents under internal record docs/investigations/ went red
  ;; here (fix c08e875e52) — the check walks the tree for every generated document, by no name
  ("ontology-freshness" "every generated document in the tree is rendered or accounted for: a whole-tree census"))
 :land t

 ;; Top-level form kinds (code DOM element names, or a call's head) whose defined NAME is
 ;; followed precisely: a function through cg:impact AND its mentions; a variable, constant or
 ;; macro through its mentions alone (a special's readers, a macro's users, by name).
 :precise ("defun" "defmethod" "defgeneric")
 :mentioned ("defvar" "defparameter" "defconstant" "defmacro" "define-symbol-macro" "DEFINE-COMPILER-MACRO")
 ;; Types, followed by the names they make: a structure's constructor, copier, predicate and
 ;; accessor prefix; a class's or condition's accessors, readers and writers.
 :type-kinds ("defstruct" "defclass" "define-condition" "deftype")
 ;; A function is followed through its mentions only into these: a variable holding it (#'F
 ;; in a table). A call to it, through a macro's expansion or not, is a code-graph edge.
 :function-holders ("defvar" "defparameter" "defconstant")
 ;; A package definition: followed by the names its change adds or drops (an export, an
 ;; import, a shadow). A name it drops that code still reads fails the scoped gate's load,
 ;; which is never scoped.
 :package-forms ("defpackage" "UIOP:DEFINE-PACKAGE")
 ;; An ASDF system's definition (in a .asd): every label whose systems' closure holds that
 ;; system; one of :DEFAULT-SYSTEMS, the full gate.
 :system-forms ("DEFSYSTEM" "ASDF:DEFSYSTEM")
 ;; Forms that change nothing at run time.
 :inert ("IN-PACKAGE")
 ;; Forms whose mention of a name declares it, not uses it: an export list, a declamation.
 :not-uses ("defpackage" "IN-PACKAGE" "DECLAIM" "EXPORT")
 ;; How far a name is followed through the forms that mention it: a changed name (0), the
 ;; names of the forms that mention it (1), theirs (2). A function's callers are not bounded:
 ;; cg:impact is transitive.
 :mention-depth 2
 ;; Everything else — defpackage, eval-when, declaim, every registration macro
 ;; (define-production, define-action ...) — is STRUCTURAL: every label whose systems' closure
 ;; holds the file; a file every label's closure holds, the full gate.

 ;; The systems every label runs against, beside those its statement names: run-all loads the
 ;; test system (and with it the engine) before the first label (run-all's LOAD-SUITE
 ;; :CL-XML-VOCABULARIES/TEST), so a structural change in a file of its closure is in every
 ;; label's image — the full gate.
 :default-systems ("cl-xml-vocabularies/test")

 ;; Trees left out of the mention index: no suite loads from them (a suite that does names the
 ;; file in its statement, which the suite table reads).
 :unindexed ("docs/investigations/" "experiments/")

 ;; A file under the source directory of a system a label's statement names (that directory
 ;; not the root's) is that label's: a system's fixtures and data, read by directory listing
 ;; (replay 1: xforms/openui/fixtures/, fix c150ec38d5).
 :system-trees t

 ;; A label's files include the source files of each system its statement names that the
 ;; :DEFAULT-SYSTEMS' closure does not hold — the system the label brings, as a path literal
 ;; brings a file: a change to one of them selects it, and what they read are its roots.
 ;; (internal record of 2026-12-19, internal record of 2026-12-19 F6: the net suites' code comes only through their test systems,
 ;; defined in the root's .asd, and %NET-SUITE names its runners through variables, so a
 ;; change all in src/net/ selected no net suite.)
 :own-systems t

 ;; A selected label selects the labels it NEEDS: those whose system (or a package that
 ;; system's files define) a file of a system it brings names, when none of its own systems'
 ;; closures loads it — its cells read another suite's test code by name and pass in a full
 ;; gate only because that suite ran first (internal record of 2026-12-19, internal record of 2026-12-19 F6: net-http3's NAMES cell
 ;; and CL-XML-VOCABULARIES/NET-HTTP-TEST). Derived from the tree, not named by hand.
 :needs t

 ;; Labels that judge OTHER labels' outcomes in the same run: selected whenever one of those
 ;; is (a scoped run that ran a corpus without its judge would leave the outcomes unjudged).
 ;; Each row: (JUDGE (JUDGED ...) WHY). From replay 2's host reds (advisory-cap, case-register).
 :judges
 (("advisory-cap" ("xslt30-consing-ceilings" "xslt30-skip-ceilings" "qt3-consing-ceilings" "qt3-skip-ceilings")
   "counts the consing and skip advisories those ratchets leave (verify-everything's +ADVISORY-CAP+)")
  ("case-register" ("qt3-implemented" "qt4-gate" "xslt40-gate" "qt4-31-band" "qt3-xquery-band-booked"
                    "qt3-misc-band" "sparql-manifest-ceilings" "scxml" "qt3-applicability-pins"
                    "xslt30-10-band" "xforms" "xslt40-regex20-band" "xslt40-30-band" "schematron-conformance")
   "judges each case those suites report against test/case-register.sexp")
  ("case-register-xslt30" ("xslt30-conformance" "xslt30-ceilings")
   "judges the xslt30 block's cases (test/case-register.lisp +CASE-REGISTER-XSLT30-SUITES+)"))

 ;; Hand rows: a path (prefix) read by a label through a COMPUTED path that neither the suite
 ;; table nor the mention scan can see. Each row: (PREFIX (LABEL ...) WHY). Filled by the replay.
 :file-labels ()

 ;; A non-Lisp file is found by the Lisp forms that name it: by its path from the root, or by
 ;; its file name when no other tracked file shares that name (a shared name, README.md or
 ;; narrative.md, is matched by path only). A file nothing names selects ALWAYS and the land
 ;; shard only.
 )

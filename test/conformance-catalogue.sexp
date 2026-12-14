;;;; test/conformance-catalogue.sexp — the label conformance-catalogue's booking
;;;; (test/conformance-catalogue-tests.lisp, internal record of 2026-12-06): per set of the conformance
;;;; catalogue its cases CL fails, each with the reason, and its skips.
;;;; GATE-40-JUDGE reads :fail and :skip; REASONS holds every booked case to its :cases entry.

(:sets
 (("xslt:plan-0763" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0773" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0774" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0776" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0779" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0780" :fail ("plan-0780-se-not-in-false-branch") :skip 4
   :reason "1 case CL fails, each with its reason below"
   :cases (("plan-0780-se-not-in-false-branch"
            . "internal record of 2026-12-06's cell se-not-in-false-branch (group e; spec:xslt-30#static-expression, XSLT 3.0): the text gives `err XPST0017', CL `ok <out/>', here and at internal record of 2026-12-06's head (one of the four cells its record leaves departing)")))
  ("xslt:plan-0781" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0786" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0787" :fail ("plan-0787-S5o-global-in-used-through-an-override-clone") :skip 0
   :reason "1 case CL fails, each with its reason below"
   :cases (("plan-0787-S5o-global-in-used-through-an-override-clone"
            . "CL departs from the text, as its census plan recorded (internal record of 2026-12-05.txt): internal record of 2026-12-05 s2-cells.txt cell S5o-global-in-used-through-an-override-clone; expected from the text: XSLT 3.0 §24.1.4 fn:type-available; XSLT 3.0 §3.5.5 Declarations Local to a Package; XSLT 3.0 §3.5.3.3 Overriding Components from a Used Package (S5 with the principal overriding another of P's globals: P's own global still sees P's (empty) schema set); cl=departs at the head 37e5e32e5")))
  ("xslt:plan-0789" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0777" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0796" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0798" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0799" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0802" :fail ("plan-0802-gs-for-at-cmp-40") :skip 0
   :reason "1 case CL fails, each with its reason below"
   :cases (("plan-0802-gs-for-at-cmp-40"
            . "CL departs from the text, as its census plan recorded (internal record of 2026-12-06 s2-cells.txt and its record, question 1473): an XSLT 4.0 stylesheet's pattern uses XPath 4.0's positional variable in a for expression (`for $w at $i in ...', XPath 4.0 For Expressions); CL's XPath grammar has no positional variable in a for and raises XPST0003, which the pattern reports as XTSE0340; cl=departs")))
  ("xslt:plan-0804" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0811" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0814" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0816" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0821" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0823" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0824" :fail ("plan-0824-E-outside-template-match-xsl-original-bound") :skip 0
   :reason "1 case CL fails, each with its reason below"
   :cases (("plan-0824-E-outside-template-match-xsl-original-bound"
            . "CL departs from the text, as its plan recorded (internal record of 2026-12-06 s2-cells.txt: DEPARTS, CL <out/>, text XPST0008): $xsl:original outside xsl:override, in a template pattern, names no variable in scope: XPST0008 (XSLT 3.0 spec:xslt-30#scope-of-variables; XPath 3.1 §3.1.2 Variable References); CL compiles it and the pattern matches nothing: the XPST0008 arm leaves the reserved xsl: spelling alone, since xsl:override binds it (internal record of 2026-12-06 F1, kept so under decision of 2026-12-06); cl=departs")))
  ("xslt:plan-0825" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0883" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0891" :fail ("plan-0891-x-try-attr") :skip 0
   :reason "1 case CL fails, each with its reason below"
   :cases (("plan-0891-x-try-attr"
            . "internal record of 2026-12-08's x cell try-attr (x-cells.lisp; spec:xslt-30#try-catch, spec:xslt-30#result-tree-construction): the text gives the uncaught SENR0001 (XSLT 3.0 §8.3: a serialization error while serializing the principal result is treated as occurring after the transformation has finished and cannot be caught), CL catches it inside xsl:try and answers <caught/> (internal record of 2026-12-08 s1-cl-cells.txt, DEPARTS; internal record of 2026-12-08 REPORT.md question 1)")))
  ("xslt:plan-0902" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0906" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0924" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0937" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0970" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0951" :fail nil :skip 10
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0979" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0982" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0987" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0992" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-0993" :fail nil :skip 88
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt:plan-1001" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("xslt40:plan-0951" :fail ("plan-0951-docempty-10-region" "plan-0951-docempty-10-stylesheet") :skip 0
   :reason "2 cases CL fails, each with its reason below"
   :cases (("plan-0951-docempty-10-region"
            . "internal record of 2026-12-08's cell (decision of 2026-12-08), accepted under reading T (switch 1 lower-version-stylesheets=honour-stylesheet-version): XPTY0004 there still (test/engine-gaps.lisp TEST-PLAN-0937-ONE-DOT-OH-UNDER-40, under WITH-READING-T). Under reading D, the default at the 4.0 level since decision of 2026-12-11 (internal record of 2026-12-11), the 1.0 region takes XSLT 4.0's document#2, whose second argument is optional, and () is admitted; the catalogue's answer is the one accepted, and what D answers is internal record of 2026-12-11's REPORT's to decide")
           ("plan-0951-docempty-10-stylesheet"
            . "internal record of 2026-12-08's cell (decision of 2026-12-08), accepted under reading T (switch 1 lower-version-stylesheets=honour-stylesheet-version): XPTY0004 there still (test/engine-gaps.lisp TEST-PLAN-0937-ONE-DOT-OH-UNDER-40, under WITH-READING-T). Under reading D, the default at the 4.0 level since decision of 2026-12-11 (internal record of 2026-12-11), the version 1.0 stylesheet takes XSLT 4.0's document#2, whose second argument is optional, and () is admitted; the catalogue's answer is the one accepted, and what D answers is internal record of 2026-12-11's REPORT's to decide")))
  ("xslt40:plan-0993" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0761/plan-0761.xml" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0779/plan-0779.xml" :fail nil :skip 125
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0781/plan-0781.xml" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0785/plan-0785.xml" :fail nil :skip 1550
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0788/plan-0788.xml" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0767/plan-0767.xml" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0797/plan-0797.xml" :fail nil :skip 30
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0817/plan-0817.xml" :fail nil :skip 387
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0825/plan-0825.xml" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0883/plan-0883.xml" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0937/plan-0937.xml" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0979/plan-0979.xml" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt31:plan-0993/plan-0993.xml" :fail nil :skip 20
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0761/plan-0761.xml" :fail nil :skip 809
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0779/plan-0779.xml" :fail nil :skip 100
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0781/plan-0781.xml" :fail nil :skip 70
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0785/plan-0785.xml" :fail nil :skip 289
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0788/plan-0788.xml" :fail nil :skip 67
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0767/plan-0767.xml" :fail nil :skip 3
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0797/plan-0797.xml" :fail nil :skip 217
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0817/plan-0817.xml" :fail nil :skip 102
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0825/plan-0825.xml" :fail nil :skip 18
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0883/plan-0883.xml" :fail nil :skip 2
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0937/plan-0937.xml" :fail nil :skip 4
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0979/plan-0979.xml" :fail nil :skip 20
   :reason "every case passes or is skipped by its dependency"
   :cases nil)
  ("qt40:plan-0993/plan-0993.xml" :fail nil :skip 0
   :reason "every case passes or is skipped by its dependency"
   :cases nil)))

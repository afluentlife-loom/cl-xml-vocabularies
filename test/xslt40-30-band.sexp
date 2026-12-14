;;;; test/xslt40-30-band.sexp — the xslt40 corpus booked for the gate (test/gate-40.lisp).
;;;; Measured 2026-12-01, the x86-64 Intel Mac, play/intel-fwc: base 92b92ab4 + internal record of 2026-12-01 S2. Printed by WRITE-GATE-40-BOOKING; do not edit by hand —
;;;; re-measure and re-print. (SET :fail CASES :skip CEILING :reason R [:unstable CASES])
(:corpus "xslt40"
 :measured "2026-12-01, the x86-64 Intel Mac, play/intel-fwc: base 92b92ab4 + internal record of 2026-12-01 S2"
 :sets
 (
  ("match" :fail nil :skip 0
   :reason "clean")
  ("mode" :fail nil :skip 0
   :reason "clean")
  ("function" :fail nil :skip 0
   :reason "clean")
  ("import" :fail nil :skip 0
   :reason "clean")
  ("include" :fail ("include-0904a" "include-0905a") :skip 0
   :reason "2 failing when booked (2026-12-01, the x86-64 Intel Mac, play/intel-fwc: base 92b92ab4 + internal record of 2026-12-01 S2): 2 an error the case expects is not raised; at XSLT 3.0 (internal record of 2026-11-29, internal record of 2026-12-01): include-0904a expected error XTSE0630, transform succeeded [gap diamond-include-40-rule-at-30]; include-0905a expected error XTSE0630, transform succeeded [gap diamond-include-40-rule-at-30]")
  ("variable" :fail ("variable-4901a") :skip 0
   :reason "1 failing when booked (2026-12-01, the x86-64 Intel Mac, play/intel-fwc: base 92b92ab4 + internal record of 2026-12-01 S2): 1 another error raised; at XSLT 3.0 (internal record of 2026-11-29, internal record of 2026-12-01): variable-4901a expected error XTDE0640, got: XPST0008 — $v is not in scope within its own declaration (XSLT 3.0 §9.9)  [greedy: none of expected in {XPST00 [spec-correct global-self-reference-xpst0008]")
  ("higher-order-functions" :fail nil :skip 0
   :reason "clean")
  ("current" :fail nil :skip 0
   :reason "clean")
  ("current-output-uri" :fail nil :skip 0
   :reason "clean")
  ("function-available" :fail nil :skip 0
   :reason "clean")
  ("key" :fail nil :skip 0
   :reason "clean")
  ("system-property" :fail nil :skip 0
   :reason "clean")
  ("xml-to-json" :fail nil :skip 0
   :reason "clean")
  ("analyze-string" :fail nil :skip 0
   :reason "clean")
  ("apply-templates" :fail nil :skip 0
   :reason "clean")
  ("construct-node" :fail nil :skip 0
   :reason "clean")
  ("for-each-group" :fail nil :skip 0
   :reason "clean")
  ("merge" :fail nil :skip 0
   :reason "clean")
  ("next-match" :fail nil :skip 0
   :reason "clean")
  ("sequence" :fail nil :skip 0
   :reason "clean")
  ("sort" :fail nil :skip 0
   :reason "clean")
  ("source-document" :fail nil :skip 0
   :reason "clean")
  ("switch" :fail nil :skip 0
   :reason "clean")
  ("error" :fail nil :skip 0
   :reason "clean")
  ("regex" :fail nil :skip 0
   :reason "clean")
  ("regex-syntax" :fail nil :skip 0
   :reason "clean")
  ("arrays" :fail nil :skip 0
   :reason "clean")
  ("date" :fail nil :skip 0
   :reason "clean")
  ("type" :fail nil :skip 0
   :reason "clean")
  ("type-alias" :fail ("type-alias-001b") :skip 0
   :reason "1 failing when booked (2026-12-01, the x86-64 Intel Mac, play/intel-fwc: base 92b92ab4 + internal record of 2026-12-01 S2): 1 another error raised; at XSLT 3.0 (internal record of 2026-11-29, internal record of 2026-12-01): type-alias-001b expected error XPST0003, got: xsl:function complex result: XPST0051: as=\"Q{http://saxon.sf.net/complex}complex\" does not name a type [spec-correct undeclared-type-name-xpst0051]")))

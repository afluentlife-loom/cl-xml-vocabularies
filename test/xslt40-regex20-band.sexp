;;;; test/xslt40-regex20-band.sexp — the xslt40 corpus booked for the gate (test/gate-40.lisp).
;;;; Measured 2026-11-28, the x86-64 Intel Mac, play/intel-vbt: base 80cac50c + internal record of 2026-11-28 S2. Printed by WRITE-GATE-40-BOOKING; do not edit by hand —
;;;; re-measure and re-print. (SET :fail CASES :skip CEILING :reason R [:unstable CASES])
(:corpus "xslt40"
 :measured "2026-11-28, the x86-64 Intel Mac, play/intel-vbt: base 80cac50c + internal record of 2026-11-28 S2"
 :sets
 (
  ("regex-syntax-xslt20" :fail ("regex-syntax-xslt20-0984"
                                "regex-syntax-xslt20-0987") :skip 4
   :reason "2 failing when booked (2026-11-28, the x86-64 Intel Mac, play/intel-vbt: base 80cac50c + internal record of 2026-11-28 S2): 2 a wrong answer; at the XPath 2.0 regex dialect (internal record of 2026-11-28): regex-syntax-xslt20-0984 assert /true => NIL
  result: <?xml version=\"1.0\" encoding=\"us-ascii\"?>
<regex value=\"[\\w]\">
  <string value=\"&#8968;\" cp=\"8968\" expected-ma; regex-syntax-xslt20-0987 assert /true => NIL
  result: <?xml version=\"1.0\" encoding=\"us-ascii\"?>
<regex value=\"[\\c]\">
  <string value=\"&#838;\" cp=\"838\" expected-matc")))

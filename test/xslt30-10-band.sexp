;;;; test/xslt30-10-band.sexp — the xslt30 corpus booked for the gate (test/gate-40.lisp).
;;;; Measured 2026-11-29, the Intel, play/intel-bcg: base ee67290e + internal record plan-0632 S2. Printed by WRITE-GATE-40-BOOKING; do not edit by hand —
;;;; re-measure and re-print. (SET :fail CASES :skip CEILING :reason R [:unstable CASES])
(:corpus "xslt30"
 :measured "2026-11-29, the Intel, play/intel-bcg: base ee67290e + internal record plan-0632 S2"
 :sets
 (
  ("mode" :fail ("mode-0801b") :skip 0
   :reason "1 failing when booked (2026-11-29, the Intel, play/intel-bcg: base ee67290e + internal record plan-0632 S2): 1 an error the case expects is not raised; at XSLT 3.0 under backwards-compatible processing (decision 1065, internal record plan-0632): mode-0801b: another processor's choice — each `b' twin (and bug-4702) a recoverable error SIGNALLED (XTRE0540), strip-space-019 XTRE0270, package-version-912b an error of its own; this engine recovers, as libxslt does (internal record plan-0626 F2: xsltproc's answer is the `a' twin's)")
  ("package-version" :fail ("package-version-912b") :skip 0
   :reason "1 failing when booked (2026-11-29, the Intel, play/intel-bcg: base ee67290e + internal record plan-0632 S2): 1 another error raised; at XSLT 3.0 under backwards-compatible processing (decision 1065, internal record plan-0632): package-version-912b: another processor's choice — each `b' twin (and bug-4702) a recoverable error SIGNALLED (XTRE0540), strip-space-019 XTRE0270, package-version-912b an error of its own; this engine recovers, as libxslt does (internal record plan-0626 F2: xsltproc's answer is the `a' twin's)")
  ("import" :fail ("import-0502b" "import-0902b") :skip 0
   :reason "2 failing when booked (2026-11-29, the Intel, play/intel-bcg: base ee67290e + internal record plan-0632 S2): 2 an error the case expects is not raised; at XSLT 3.0 under backwards-compatible processing (decision 1065, internal record plan-0632): import-0502b, import-0902b: another processor's choice — each `b' twin (and bug-4702) a recoverable error SIGNALLED (XTRE0540), strip-space-019 XTRE0270, package-version-912b an error of its own; this engine recovers, as libxslt does (internal record plan-0626 F2: xsltproc's answer is the `a' twin's)")
  ("include" :fail ("include-0702b") :skip 0
   :reason "1 failing when booked (2026-11-29, the Intel, play/intel-bcg: base ee67290e + internal record plan-0632 S2): 1 an error the case expects is not raised; at XSLT 3.0 under backwards-compatible processing (decision 1065, internal record plan-0632): include-0702b: another processor's choice — each `b' twin (and bug-4702) a recoverable error SIGNALLED (XTRE0540), strip-space-019 XTRE0270, package-version-912b an error of its own; this engine recovers, as libxslt does (internal record plan-0626 F2: xsltproc's answer is the `a' twin's)")
  ("strip-space" :fail ("strip-space-019") :skip 0
   :reason "1 failing when booked (2026-11-29, the Intel, play/intel-bcg: base ee67290e + internal record plan-0632 S2): 1 another error raised; at XSLT 3.0 under backwards-compatible processing (decision 1065, internal record plan-0632): strip-space-019: another processor's choice — each `b' twin (and bug-4702) a recoverable error SIGNALLED (XTRE0540), strip-space-019 XTRE0270, package-version-912b an error of its own; this engine recovers, as libxslt does (internal record plan-0626 F2: xsltproc's answer is the `a' twin's)")
  ("apply-templates" :fail ("conflict-resolution-0102b"
                            "conflict-resolution-0104b"
                            "conflict-resolution-0108b"
                            "conflict-resolution-0110b"
                            "conflict-resolution-1202b") :skip 0
   :reason "5 failing when booked (2026-11-29, the Intel, play/intel-bcg: base ee67290e + internal record plan-0632 S2): 5 an error the case expects is not raised; at XSLT 3.0 under backwards-compatible processing (decision 1065, internal record plan-0632): conflict-resolution-0102b, conflict-resolution-0104b, conflict-resolution-0108b, conflict-resolution-0110b, conflict-resolution-1202b: another processor's choice — each `b' twin (and bug-4702) a recoverable error SIGNALLED (XTRE0540), strip-space-019 XTRE0270, package-version-912b an error of its own; this engine recovers, as libxslt does (internal record plan-0626 F2: xsltproc's answer is the `a' twin's)")
  ("bug" :fail ("bug-4702") :skip 0
   :reason "1 failing when booked (2026-11-29, the Intel, play/intel-bcg: base ee67290e + internal record plan-0632 S2): 1 an error the case expects is not raised; at XSLT 3.0 under backwards-compatible processing (decision 1065, internal record plan-0632): bug-4702: another processor's choice — each `b' twin (and bug-4702) a recoverable error SIGNALLED (XTRE0540), strip-space-019 XTRE0270, package-version-912b an error of its own; this engine recovers, as libxslt does (internal record plan-0626 F2: xsltproc's answer is the `a' twin's)")))

;;;; data/windows-platform-differences.sexp — THE NAMED PLATFORM-DIFFERENCE
;;;; LIST of the engine on Windows (internal record of 2026-12-16; David, 2026-12-15/16: "Windows
;;;; supported" is the engine on Windows — the W3C corpora (QT3, QT4, XSLT 3.0,
;;;; XSLT 4.0) and the engine's own suites, run from Lisp — minus a NAMED
;;;; platform-difference list; not the whole gate).
;;;;
;;;; Every difference between SBCL for Windows and Linux on the same commit,
;;;; measured by internal record of 2026-12-16's instruments (internal record docs/investigations/plan-1134/),
;;;; that is the PLATFORM's and not an engine defect or a harness matter: the
;;;; host lacks a facility a suite or case needs, or Windows answers a
;;;; question differently by design. Anything not named here that differs
;;;; is a defect to repair.
;;;;
;;;; :SUITES — (LABEL REASON :facility F): a gate label that cannot produce
;;;; its Linux result on Windows, and the facility it needs.
;;;; :CELLS — (LABEL REASON :facility F :checks (PREFIX ...) :fails N): cells
;;;; of a suite that runs, which skip or differ on Windows for the same kind of
;;;; reason, each entry NAMING its cells (internal record of 2026-12-19; internal record of 2026-12-17 R2), so a new
;;;; Windows-only red inside the label is RED: :CHECKS, prefixes of the check
;;;; names that differ, for a suite whose results stream carries its checks
;;;; (every check failing on one system only must start with one, and each
;;;; must match a differing check); :FAILS, Windows's fail count less Linux's,
;;;; for a suite whose stream carries only its counts (met exactly). A check
;;;; passing on one side and absent on the other (a name carrying a per-run
;;;; value, or a skip) is not judged, so no prefix names a skip: a prefix is
;;;; as narrow as the failing cells, never a family that would absorb a new
;;;; red beside them. An entry naming neither is RED.
;;;; :CASES — (CORPUS SET CASE REASON): a W3C corpus case whose Windows
;;;; outcome differs from Linux's for a platform reason.
;;;; :UNDETERMINED — (LABEL REASON): a difference whose cause is not yet
;;;; known: never a platform difference until it is.
;;;; :OUTSIDE — what "the engine on Windows" leaves out by decision, so no
;;;; measurement is read as covering it.
(:suites
 (("xforms" "the XForms test system loads cl+ssl (submission over https), which opens the OpenSSL shared library when it loads; on a Windows host without one CFFI finds none of libcrypto-3-x64.dll, libcrypto-1_1-x64.dll, libeay32.dll and the suite has no result (internal record of 2026-12-16 pass 1; in a run where an earlier suite had not yet loaded cl+ssl the system loaded and failed only on its fixtures' URIs, since repaired)"
   :facility "an OpenSSL DLL (libcrypto-3-x64.dll) on PATH")
  ("qt4-extension-pins" "its child loads the test system, and the pins of internal record of 2026-12-04 (update lists told by the change log) reach a system that loads cl+ssl: without an OpenSSL DLL the child dies there, after the EXPath and binary pins have run (internal record of 2026-12-16 pass 1)"
   :facility "an OpenSSL DLL (libcrypto-3-x64.dll) on PATH")
  ("live-includes" "its server is clack's hunchentoot handler, which loads cl+ssl: on a Windows host without an OpenSSL DLL the handler does not load and the suite reports no result (internal record of 2026-12-16 pass 2; its own test file reads on Windows since internal record of 2026-12-16)"
   :facility "an OpenSSL DLL (libcrypto-3-x64.dll) on PATH")
  ("pg-collation-oracle" "its oracle is a PostgreSQL server (psql) the engine's collations are compared with; skipped whole by name where psql is absent, as on any host without it"
   :facility "psql and a PostgreSQL server"))
 :cells
 (("dependents-smoke" "fluent-mcp-dev, fluent-mcp-test, fluent-ingest and shuttle load cl+ssl at load: red without an OpenSSL DLL; cl-ooxml skips by name (its schema root is an absolute path of its author's machine)"
   :facility "an OpenSSL DLL (libcrypto-3-x64.dll) on PATH"
   :fails 4)
  ("xlink-conformance" "the two spec-copies cells whose planted tree is links into specs/ skip by name"
   :facility "symbolic links"
   :fails 0)
  ("engine-gap-regressions" "gap158: an empty process environment variable answers \"\" — Windows keeps no variable with an empty value; test-plan-1134-tz-pack-source plants a pack from the host's zoneinfo and skips by name without one"
   :facility "an empty environment variable; a host zoneinfo"
   :checks ("gap158: an empty process environment variable answers "))
  ("qt3-consing-ceilings" "prod/TryCatchExpr.xml conses 4.1 MB on SBCL for Windows against its 4.0 MB ceiling (3.9 MB on Linux): an allocation measure taken on another host"
   :facility "Linux's allocation profile"
   :fails 1)
  ("gate-results" "two cells (internal record of 2026-12-17, measured on SBCL for Windows against the the x86-64 Linux machine SBCL from copies of one commit): a real lose() — SBCL for Windows prints the fatal banner and its message and no frames, so the crash cell's frame-zero assertion (%FRAME-ZERO-PRINTED-P) has nothing to read; every clone refused — a tree copied in Lisp keeps no write date, as SBCL for Windows has no SB-POSIX UTIMES (HARNESS-OS:%SET-WRITE-DATE), so the seeding cell's same-write-dates check differs; and (internal record of 2026-12-17, the live pin's child now loading ASDF itself, so it runs in any copy) the SIGCHLD live pin's three cells — their child's first form sets SB-UNIX:SIGCHLD to SIG_DFL, a signal SBCL for Windows has no name for, so the child stops at that form (exit 1 in 1 s)"
   :facility "lose()'s frame print; SB-POSIX UTIMES; SIGCHLD"
   :fails 5)
  ("xqueryx-tests" "(internal record of 2026-12-17, runs to its end on Windows since the fixture sweep) the two json-doc cells of +JSON-RELATIVE-REFERENCE-CELLS+ whose fixture is named q-j-star*.json fail — Windows takes no `*' in a file name, so the file is never written; TZ-F5 and GH2 (26 cells) plant a time-zone tree from the host's zoneinfo and skip by name without one"
   :facility "`*' in a file name; a host zoneinfo"
   :checks ("F&O 3.1 §14.6.1 relative reference q-j-star*.json evaluates: ")))
 :cases
 ()
 :undetermined
 (("streaming-memory" "its child's read of the 20 MB fixture fails with code 4 in both the system-call and the stream path (internal record of 2026-12-16 R3). internal record of 2026-12-17 S6: not the handles — the child holds 156 after its load and gains about 2 per measure (about 600 after 228); not the read's size — STREAMING-MEMORY:GATE run in-process on SBCL for Windows answers 334/0, Linux's count; the failure is a READ, `couldn't read from' with errno 4, which on POSIX is EINTR and which SBCL for Windows prints as Win32 error 4's text. Through the gate's own child it did not recur with a prelude observing it, with or without the sampler's INTERRUPT-THREAD: intermittent, cause not established"))
 :outside
 (("the land-time block" "tools/land-shard.sh, a shell script, is its driver (data/harness-platform.sexp :POSIX-ONLY \"land\")")
  ("POSIX-only cells" "data/harness-platform.sexp :POSIX-ONLY: the cells whose subject is a shell or Perl script skip off POSIX by name")
  ("the CCL suites" "no Clozure CL on the measuring host, on either system")))

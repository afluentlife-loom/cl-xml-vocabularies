;;;; data/harness-platform.sexp — what the gate's harness asks of its host
;;;; beyond Lisp (internal record of 2026-12-15): every place the project's Lisp starts a program,
;;;; declared with its class and why, and the suites (or their cells) that
;;;; need a POSIX host because their subject is a shell or Perl script.
;;;;
;;;; :SITES — (FILE FORM PROGRAM CLASS REASON [:count N]), one per program
;;;; call site of a tracked .lisp file (tools/external-programs.lisp CENSUS:
;;;; FILE, the top-level FORM holding the call, the PROGRAM read off it —
;;;; :computed where the argv is a variable's — and N such calls). CLASS:
;;;;   :essential         git (the subject is a repository), an SBCL child (a
;;;;                      cold compile, a suite in its own image), or an
;;;;                      external ORACLE the suite compares the engine with
;;;;                      (Saxon, psql, ICU, another engine, an Apple tool),
;;;;                      skipped by the suite where it is absent
;;;;   :about-the-script  the suite's subject IS the script it runs (sh, perl,
;;;;                      sed reading the script's own program)
;;;;   :outside-the-gate  a tool or fixture no gate suite runs (fetching,
;;;;                      provisioning, a pilot)
;;;;   :engine            the engine's own run-time use (src/), not the harness
;;;;   :exception         an incidental program KEPT, named, with why — each a
;;;;                      question for its owner, never a default
;;;; There is no :incidental class: an incidental program (rm, cp, ln, chmod,
;;;; env, mktemp, shasum, patch, ls, sed, sh -c, true, sleep, which, date) is
;;;; run from Lisp (tools/harness-os.lisp), and the gate's guard refuses an
;;;; undeclared site (suite external-programs).
;;;;
;;;; :POSIX-ONLY — (LABEL REASON [:cells WHICH]): the gate label, and why it
;;;; needs a POSIX host. A label with :cells runs elsewhere without those
;;;; cells (each skips by HARNESS-OS:POSIX-HOST-P, or is not read there);
;;;; one without is POSIX-only whole.

(:sites
 (
("interface-builder/test/ib1-round-trip.lisp" "defun ibtool-verdict" "xcrun"
   :ESSENTIAL
   "an Apple tool is the oracle (ibtool): a macOS-only suite, skipped where xcrun is absent")
  ("interface-builder/test/ib1-round-trip.lisp" "defun ibtool-refuses-p" "xcrun"
   :ESSENTIAL
   "an Apple tool is the oracle (ibtool): a macOS-only suite, skipped where xcrun is absent")
  ("pilot/structured-docs/doc-pilot.lisp" "defun sha" "shasum"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun %sh" "sh"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun %local-clone-with" "sh"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun tree-digest" "cd"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun %file-count" "cd"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun %apply-fill" "cd"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun %apply-fill" "rm"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun fill-corpus" "rm"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun fill-corpus" "git"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun fill-corpus" "curl"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun fill-corpus" "chmod"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate" :count 2)
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun link-into" "test"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("pilot/structured-docs/fixtures/corpus-cache.lisp" "defun link-into" "rm"
   :OUTSIDE-THE-GATE
   "a pilot's fixture copy, never loaded by the gate")
  ("src/docrecord/index.lisp" "defun claude-memory-directory" "git"
   :ENGINE
   "the engine's own use at run time, not the harness's (its Windows defects are another plan's)")
  ("src/graph/oracle.lisp" "defun cypher-raw" "docker"
   :ENGINE
   "the engine's own use at run time, not the harness's (its Windows defects are another plan's)")
  ("src/http/http-scheme.lisp" "defun fetch" "curl"
   :ENGINE
   "the engine's own use at run time, not the harness's (its Windows defects are another plan's)")
  ("src/swift-dom/reader.lisp" "defun swift-xml" :COMPUTED
   :ENGINE
   "the engine's own use at run time, not the harness's (its Windows defects are another plan's)")
  ("src/net/http2/test/h3.lisp" "defun check-curl" :COMPUTED
   :ESSENTIAL
   "an external HTTP implementation is the oracle (curl, nghttp2's tools, caddy; internal record of 2026-12-17): a named skip where absent")
  ("src/net/http2/test/h3.lisp" "defun curl" "sh"
   :EXCEPTION
   "the interop cells' command lines through sh as selvedge wrote them (pipes, redirections; internal record of 2026-12-17): POSIX-only cells, a named skip elsewhere; their argv rewrite is a question for the owner, made blind here for caddy and nghttp2, which this host lacks")
  ("src/net/http2/test/h3.lisp" "defun check-curl" "-s"
   :EXCEPTION
   "the interop cells' command lines through sh as selvedge wrote them (pipes, redirections; internal record of 2026-12-17): POSIX-only cells, a named skip elsewhere; their argv rewrite is a question for the owner, made blind here for caddy and nghttp2, which this host lacks" :count 4)
  ("src/net/http2/test/h4.lisp" "defun check-tls-interop" :COMPUTED
   :ESSENTIAL
   "the Swift interop client is the oracle (Network.framework's QUIC, URLSession's HTTP/2; internal record of 2026-12-17): a macOS-only cell, a named skip where swiftc is absent")
  ("src/net/http2/test/h4.lisp" "defun check-tls-interop" "sh"
   :EXCEPTION
   "the interop cells' command lines through sh as selvedge wrote them (pipes, redirections; internal record of 2026-12-17): POSIX-only cells, a named skip elsewhere; their argv rewrite is a question for the owner, made blind here for caddy and nghttp2, which this host lacks")
  ("src/net/http2/test/h4.lisp" "defun interop-client" "swiftc"
   :ESSENTIAL
   "an Apple or Swift tool is the oracle (swiftc, osascript, xcrun): a macOS-only cell, skipped where the tool is absent")
  ("src/net/http2/test/h5.lisp" "defun check-tls-client-against-openssl" :COMPUTED
   :ESSENTIAL
   "OpenSSL 3 is the oracle (its verify, s_server, req; internal record of 2026-12-17): a named skip where none is found" :count 2)
  ("src/net/http2/test/h6.lisp" "defun call-with-caddy" "env"
   :EXCEPTION
   "the interop cells' command lines through sh as selvedge wrote them (pipes, redirections; internal record of 2026-12-17): POSIX-only cells, a named skip elsewhere; their argv rewrite is a question for the owner, made blind here for caddy and nghttp2, which this host lacks")
  ("src/net/http2/test/h6.lisp" "defun call-with-caddy" "tail"
   :EXCEPTION
   "the interop cells' command lines through sh as selvedge wrote them (pipes, redirections; internal record of 2026-12-17): POSIX-only cells, a named skip elsewhere; their argv rewrite is a question for the owner, made blind here for caddy and nghttp2, which this host lacks")
  ("src/net/http2/test/h6.lisp" "defun call-with-scratch" "~a"
   :EXCEPTION
   "the interop cells' command lines through sh as selvedge wrote them (pipes, redirections; internal record of 2026-12-17): POSIX-only cells, a named skip elsewhere; their argv rewrite is a question for the owner, made blind here for caddy and nghttp2, which this host lacks")
  ("src/net/http2/test/h6.lisp" "defun check-client-against-nghttpd" :COMPUTED
   :ESSENTIAL
   "an external HTTP implementation is the oracle (curl, nghttp2's tools, caddy; internal record of 2026-12-17): a named skip where absent")
  ("src/net/http2/test/h6.lisp" "defun check-goaway-from-caddy" "curl"
   :EXCEPTION
   "the interop cells' command lines through sh as selvedge wrote them (pipes, redirections; internal record of 2026-12-17): POSIX-only cells, a named skip elsewhere; their argv rewrite is a question for the owner, made blind here for caddy and nghttp2, which this host lacks")
  ("src/net/http2/test/h6.lisp" "defun shell" "sh"
   :EXCEPTION
   "the interop cells' command lines through sh as selvedge wrote them (pipes, redirections; internal record of 2026-12-17): POSIX-only cells, a named skip elsewhere; their argv rewrite is a question for the owner, made blind here for caddy and nghttp2, which this host lacks")
  ("src/net/http2/test/h6.lisp" "defun check-server-against-curl" "~a"
   :EXCEPTION
   "the interop cells' command lines through sh as selvedge wrote them (pipes, redirections; internal record of 2026-12-17): POSIX-only cells, a named skip elsewhere; their argv rewrite is a question for the owner, made blind here for caddy and nghttp2, which this host lacks" :count 5)
  ("src/net/http2/test/h6.lisp" "defun check-server-against-nghttp2" "~a"
   :EXCEPTION
   "the interop cells' command lines through sh as selvedge wrote them (pipes, redirections; internal record of 2026-12-17): POSIX-only cells, a named skip elsewhere; their argv rewrite is a question for the owner, made blind here for caddy and nghttp2, which this host lacks" :count 5)
  ("src/net/http3/test/judges.lisp" "defun h2spec-verdicts" :COMPUTED
   :ESSENTIAL
   "h2spec is the oracle, an outside judge of the HTTP/2 server (internal record of 2026-12-19): a named skip where it is absent")
  ("src/net/http3/test/judges.lisp" "defun h3spec-verdicts" :COMPUTED
   :ESSENTIAL
   "h3spec is the oracle, an outside judge of the HTTP/3 server (internal record of 2026-12-19): a named skip where it is absent")
  ("src/net/quic/test/datagrams.lisp" "defun check-network-framework-datagram" :COMPUTED
   :ESSENTIAL
   "the Swift interop client is the oracle (Network.framework's QUIC, URLSession's HTTP/2; internal record of 2026-12-17): a macOS-only cell, a named skip where swiftc is absent")
  ("src/net/quic/test/flow.lisp" "defun check-large-echo" :COMPUTED
   :ESSENTIAL
   "the Swift interop client is the oracle (Network.framework's QUIC, URLSession's HTTP/2; internal record of 2026-12-17): a macOS-only cell, a named skip where swiftc is absent")
  ("src/net/quic/test/interop.lisp" "defun check-network-framework" :COMPUTED
   :ESSENTIAL
   "the Swift interop client is the oracle (Network.framework's QUIC, URLSession's HTTP/2; internal record of 2026-12-17): a macOS-only cell, a named skip where swiftc is absent")
  ("src/net/quic/test/interop.lisp" "defun interop-client" "swiftc"
   :ESSENTIAL
   "an Apple or Swift tool is the oracle (swiftc, osascript, xcrun): a macOS-only cell, skipped where the tool is absent")
  ("src/net/quic/test/q1.lisp" "defun openssl-3" :COMPUTED
   :ESSENTIAL
   "OpenSSL's version asked, so only an OpenSSL 3 is taken for an oracle (a Mac's /usr/bin/openssl is LibreSSL; internal record of 2026-12-17)")
  ("src/net/quic/test/q4.lisp" "defun check-network-framework-echo" :COMPUTED
   :ESSENTIAL
   "the Swift interop client is the oracle (Network.framework's QUIC, URLSession's HTTP/2; internal record of 2026-12-17): a macOS-only cell, a named skip where swiftc is absent")
  ("src/net/quic/test/q5.lisp" "defun restart-under-client" :COMPUTED
   :ESSENTIAL
   "the Swift interop client is the oracle (Network.framework's QUIC, URLSession's HTTP/2; internal record of 2026-12-17): a macOS-only cell, a named skip where swiftc is absent")
  ("src/net/quic/test/q5.lisp" "defun through-relay" :COMPUTED
   :ESSENTIAL
   "the Swift interop client is the oracle (Network.framework's QUIC, URLSession's HTTP/2; internal record of 2026-12-17): a macOS-only cell, a named skip where swiftc is absent")
  ("src/net/quic/test/q6.lisp" "defun check-amplification-live" :COMPUTED
   :ESSENTIAL
   "the Swift interop client is the oracle (Network.framework's QUIC, URLSession's HTTP/2; internal record of 2026-12-17): a macOS-only cell, a named skip where swiftc is absent")
  ("src/net/quic/test/q7.lisp" "defun check-real-chain" :COMPUTED
   :ESSENTIAL
   "OpenSSL fetches APNs' chain from Apple (internal record of 2026-12-17): a live-network cell, run only with CXV_NET_LIVE set, so never in a gate")
  ("src/net/quic/test/q7.lisp" "defun openssl-verdict" :COMPUTED
   :ESSENTIAL
   "OpenSSL 3 is the oracle (its verify, s_server, req; internal record of 2026-12-17): a named skip where none is found")
  ("src/net/quic/test/recovery.lisp" "defun check-lossy-echo" :COMPUTED
   :ESSENTIAL
   "the Swift interop client is the oracle (Network.framework's QUIC, URLSession's HTTP/2; internal record of 2026-12-17): a macOS-only cell, a named skip where swiftc is absent")
  ("test/ccl-qt3.lisp" "defun run-child" :COMPUTED
   :ESSENTIAL
   "a Clozure CL child: the suite's subject is the engine on CCL (skipped where no CCL is installed)")
  ("test/ccl-smoke.lisp" "defun run-child" :COMPUTED
   :ESSENTIAL
   "a Clozure CL child: the suite's subject is the engine on CCL (skipped where no CCL is installed)")
  ("test/changeset/tests.lisp" "defun sh-git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/citation-commit-tests.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/citation-graph-tests.lisp" "defun check" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/complement-pass.lisp" "defun run-complement" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/decisions-register-tests.lisp" "defun trailer-decisions" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/decisions-register-tests.lisp" "defun check-decision-trailers" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/decisions-register-tests.lisp" "defun check-trace-pin" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/dependency-pins.lisp" "defun checkout-commit" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/dependency-pins.lisp" "defun scratch-repository-cells" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/dependency-pins.lisp" "defun quicklisp-pin-cells" "perl"
   :ABOUT-THE-SCRIPT
   "tools/quicklisp-pin.pl is the cells' subject")
  ("test/dependency-pins.lisp" "defun bootstrap-cells" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/dependency-pins.lisp" "defun bootstrap-cells" "sh"
   :ABOUT-THE-SCRIPT
   "tools/bootstrap.sh is the cells' subject (README's install runs it)")
  ("test/discipline-guards.lisp" "defun %cold-sbcl" "sbcl"
   :ESSENTIAL
   "an SBCL child: a cold compile, or a suite in an image of its own")
  ("test/gate-results-tests.lisp" "defun peak-cells" "sed"
   :ABOUT-THE-SCRIPT
   "the sed program is tools/play-worktree.sh's own ledger reader")
  ("test/gate-results-tests.lisp" "defun %sbcl-launch-forms" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/gate-results-tests.lisp" "defun child-scratch-cells" "sbcl"
   :ESSENTIAL
   "an SBCL child: a cold compile, or a suite in an image of its own")
  ("test/gate-results-tests.lisp" "defun sigchld-cells" :COMPUTED
   :ESSENTIAL
   "SBCL children (`sbcl --version', a sleeping SBCL) timed against SIGCHLD's handler" :count 3)
  ("test/gate-results-tests.lisp" "defun %saxon-processor-forms" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/gate-results-tests.lisp" "defun saxon-processor-cells" :COMPUTED
   :ESSENTIAL
   "SBCL children (`sbcl --version', a sleeping SBCL) timed after a Saxon processor is made")
  ("test/gate-results-tests.lisp" "defun live-pin-cells" "sbcl"
   :ESSENTIAL
   "an SBCL child: a cold compile, or a suite in an image of its own")
  ("test/port-citations-tests.lisp" "defun call-with-planted-port" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/hostile-input-corpus.lisp" "defun build-core" :COMPUTED
   :ESSENTIAL
   "an SBCL child: builds the core every hostile-input cell's own child starts from (internal record of 2026-12-16)")
  ("test/hostile-input-corpus.lisp" "defun start-child" :COMPUTED
   :ESSENTIAL
   "an SBCL child per hostile-input cell, so a cell that kills its image is an observation (internal record of 2026-12-16); on macOS under sandbox-exec when the caller asks (the fuzzer, outside the gate)")
  ("test/records-dev-mode-tests.lisp" "defun child" "sbcl"
   :ESSENTIAL
   "an SBCL child: a cold compile, or a suite in an image of its own")
  ("test/register-render-tests.lisp" "defun render-cells" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/register-render-tests.lisp" "defun stepping-cells" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set" :count 3)
  ("test/reltable/tests.lisp" "defun sh-git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/rev-uri/tests.lisp" "defun sh-git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/source-parse-tests.lisp" "defun tracked-lisp-files" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/source-parse-tests.lisp" "defun call-with-planted-repository" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/xqueryx-tests.lisp" "defun %sx1-cold-child" :COMPUTED
   :ESSENTIAL
   "a cold SBCL child (this runtime and core)")
  ("test/xqueryx-tests.lisp" "defun test-xquery-reader-tog6-ledger" "sed"
   :ABOUT-THE-SCRIPT
   "the sed programs are tools/play-worktree.sh's own ledger readers")
  ("test/xqueryx-tests.lisp" "defun gh3-ledger-counts" "sh"
   :ABOUT-THE-SCRIPT
   "tools/play-worktree.sh's LEDGER_COUNTS is the subject")
  ("test/xqueryx-tests.lisp" "defun q28-asd-registry" "sh"
   :ABOUT-THE-SCRIPT
   "tools/play-worktree.sh's ASD_REGISTRY is the subject")
  ("test/xqueryx-tests.lisp" "defun test-xquery-reader-q28-asd-registry" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/xqueryx-tests.lisp" "defun test-xquery-reader-plan-0054-s3-engine-revision" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("test/xqueryx-tests.lisp" "defun test-plan-0689-vocabulary-load-order" "sbcl"
   :ESSENTIAL
   "an SBCL child: a cold compile, or a suite in an image of its own")
  ("tools/audience-lint.lisp" "defun run" :COMPUTED
   :ABOUT-THE-SCRIPT
   "the runner of tools/snapshot-citations.pl and git, the suite's subject")
  ("tools/audience-lint.lisp" "defun link-cells" "perl"
   :ABOUT-THE-SCRIPT
   "tools/snapshot-citations.pl is the suite's subject" :count 9)
  ("tools/audience-lint.lisp" "defun link-cells" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/audience-lint-scan.lisp" "defun candidates" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/audience-lint-scan.lisp" "defun register-at" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/canonical-piece-matrix.lisp" "defun %run-jobs" :COMPUTED
   :ESSENTIAL
   "the Swift and Rust engines' batch drivers are the oracle (another engine on the same pieces)")
  ("tools/check-context-citations.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/citation-commit-check.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/citation-target-check.lisp" "defun living-xml-names-11-files" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/cold-compile-guard.lisp" "defun %start-child" "sbcl"
   :ESSENTIAL
   "an SBCL child: a cold compile, or a suite in an image of its own")
  ("tools/commit-reasons.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/corpus-cache.lisp" "defun %sh" "sh"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp" :count 2)
  ("tools/corpus-cache.lisp" "defun %local-clone-with" "sh"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp" :count 2)
  ("tools/corpus-cache.lisp" "defun tree-digest" "cd"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp")
  ("tools/corpus-cache.lisp" "defun %file-count" "cd"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp")
  ("tools/corpus-cache.lisp" "defun %apply-fill" "cd"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp")
  ("tools/corpus-cache.lisp" "defun %apply-fill" "rm"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp")
  ("tools/corpus-cache.lisp" "defun fill-corpus" "rm"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp")
  ("tools/corpus-cache.lisp" "defun fill-corpus" "git"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp")
  ("tools/corpus-cache.lisp" "defun fill-corpus" "curl"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp" :count 2)
  ("tools/corpus-cache.lisp" "defun fill-corpus" "shasum"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp")
  ("tools/corpus-cache.lisp" "defun fill-corpus" "mv"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp")
  ("tools/corpus-cache.lisp" "defun fill-corpus" "chmod"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp")
  ("tools/corpus-cache.lisp" "defun link-into" "test"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp")
  ("tools/corpus-cache.lisp" "defun link-into" "rm"
   :OUTSIDE-THE-GATE
   "filling, verifying and linking the corpus cache (tools/corpus.sh fill|verify|link): provisioning a host — fetching and unpacking archives — never a gate path; the gate reads CACHED-ROOT's marker in Lisp")
  ("tools/crap.lisp" "defun history-rows" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/crap.lisp" "defun %clause-churn-uri" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/crap.lisp" "defun git-commit" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/decision-trace.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/decisions-register.lisp" "defun commit-evidence" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/dependents-smoke.lisp" "defun run-dependent" "sbcl"
   :ESSENTIAL
   "an SBCL child: a cold compile, or a suite in an image of its own")
  ("tools/dist-readiness.lisp" "defun %asd-paths" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/external-programs.lisp" "defun tracked-lisp-files" "git"
   :ESSENTIAL
   "git: the tracked set the census reads (git ls-files)")
  ("tools/edit-notes.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/edit-notes.lisp" "defun self-test" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/emit-swift.lisp" "defun engine-revision" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/emit-xslt30-corpus.lisp" "defun engine-provenance" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set" :count 2)
  ("tools/export-manifest.lisp" "defun git-output" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/falsify.lisp" "defun file-text" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/gate-inert.lisp" "defun main" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/gate-readers.lisp" "defun git-lines" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/gate-scope.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — a branch's diff against its base, a file at a revision (internal record of 2026-12-18)")
  ("tools/icu-rbnf-differential.lisp" "defun rbnf-diff-icu" :COMPUTED
   :ESSENTIAL
   "ICU's RBNF is the oracle")
  ("tools/investigation-check.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/investigation-check.lisp" "defun base-octets" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/investigation-view.lisp" "defun record-edits-file" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/event-store.lisp" "defun run-stress" :COMPUTED
   :ESSENTIAL
   "an SBCL child per concurrent writer: the event store's stress cell proves appends from several processes at once (internal record of 2026-12-17 H2)")
  ("tools/landing-machine.lisp" "defun run-race" :COMPUTED
   :ESSENTIAL
   "an SBCL child per racing taker: the landing machine's race cell proves two processes taking one batch's transitions keep its chain whole (internal record of 2026-12-18 H2)")
  ("tools/worker-machine.lisp" "defun git-lines" "git"
   :ESSENTIAL
   "git: the full-gate guard reads a worker's diff, and the landing baseline main's reflog and history (internal record of 2026-12-17 S7, S8); the cells use a scratch repository")
  ("tools/land-fix.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/land-fix.lisp" "defun check" "sh"
   :ABOUT-THE-SCRIPT
   "tools/land-cells.sh, tools/land.sh's own cells (internal record of 2026-12-15), is the cells' subject")
  ("tools/layered-view.lisp" "defun probe-load-state" "sbcl"
   :ESSENTIAL
   "an SBCL child")
  ("tools/layered-view.lisp" "defun default-memory" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/layered-view.lisp" "defun tracked-memory-findings" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/layered-view.lisp" "defun self-test" :COMPUTED
   :ESSENTIAL
   "git, as a variable's argv: a scratch repository the self-test plants" :count 4)
  ("tools/literate-server.lisp" "defun tree-files" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/literate-server.lisp" "defun fetch-spec" "curl"
   :OUTSIDE-THE-GATE
   "fetching a specification over the network: an explicit act, never a gate path")
  ("tools/meta-monitor.lisp" "defun claude-memory-directory" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/meta-monitor.lisp" "defun %git-log-subjects" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/name-grammar.lisp" "defun git-commit" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/outcome-oracle.lisp" "defun %run" :COMPUTED
   :ESSENTIAL
   "PostgreSQL's psql is the oracle (skipped where none answers)")
  ("tools/perception/promise-check.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/perf-ratchet.lisp" "defun %other-sbcl-cpu-percent" "ps"
   :EXCEPTION
   "ps(1) for other SBCLs' CPU, a host probe of the performance ratchet: macOS has no /proc to read it from in Lisp, and this host cannot test a libproc replacement")
  ("tools/perf-ratchet.lisp" "defun %sysctl-brand-string" "sysctl"
   :EXCEPTION
   "sysctl(8) for macOS's chip name, a host probe of the performance ratchet: a sysctlbyname replacement cannot be tested on this host")
  ("tools/pg-collation-oracle.lisp" "defun %run" :COMPUTED
   :ESSENTIAL
   "PostgreSQL's psql is the oracle (skipped where none answers)")
  ("tools/port-citations.lisp" "defun tracked-files" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/process-measure.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/qt3-gap-anchors.lisp" "defun check" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/read-check.lisp" "defun call-with-git-output" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/record-check.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/regenerate.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/register-render-pages.lisp" "defun commit-files" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/register-render-pages.lisp" "defun full-commits" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/register-render-pages.lisp" "defun git-lines" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/rev-uri.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/rev-uri.lisp" "defun %blob-texts" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/rust-destination.lisp" "defun run" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/saxon-ee-oracle.lisp" "defun %probe-license" :COMPUTED
   :ESSENTIAL
   "Saxon on a JVM is the oracle")
  ("tools/saxon-java.lisp" "defun call-saxon" :COMPUTED
   :ESSENTIAL
   "Saxon on a JVM is the oracle")
  ("tools/saxon-java.lisp" "defun %java" :COMPUTED
   :ESSENTIAL
   "Saxon on a JVM is the oracle")
  ("tools/select-tests.lisp" "defun git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/spec-convert.lisp" "defun fetch" "curl"
   :OUTSIDE-THE-GATE
   "fetching a specification over the network: an explicit act, never a gate path")
  ("tools/spec-drafts.lisp" "defun %git" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/spec-licence-check.lisp" "defun %files-in-specs" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/spec-licence-check.lisp" "defun system-licence-findings" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/spec-licence-check.lisp" "defun %published-files" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/spec-links.lisp" "defun restricted-entries" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/spec-links.lisp" "defun restricted-site-problems" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/spec-links.lisp" "defun widened-edges" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/stream-serve.lisp" "defun route-a-verdict" :COMPUTED
   :ESSENTIAL
   "the Rust engine (weft) is the oracle")
  ("tools/tz-pack.lisp" "defun %zic" :COMPUTED
   :OUTSIDE-THE-GATE
   "zic compiles the pinned tzdata into the time-zone pack (internal record of 2026-12-16): provisioning on a POSIX host with tzcode, never in a gate" :count 2)
  ("tools/typing-kernel-check.lisp" "defun %run" :COMPUTED
   :ESSENTIAL
   "the oracles' runner: python3 with z3, and cduce (each skipped where absent)")
  ("tools/unicode-parity.lisp" "defun swift-source" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/unicode-parity.lisp" "defun swift-revision" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/upstream-threads/upstream-threads.lisp" "defun gh-authenticated-p" "gh"
   :OUTSIDE-THE-GATE
   "the GitHub CLI or the network: upstream threads read on request, never in a gate")
  ("tools/upstream-threads/upstream-threads.lisp" "defun live-fetcher" :COMPUTED
   :OUTSIDE-THE-GATE
   "the GitHub CLI or the network: upstream threads read on request, never in a gate")
  ("tools/verify-everything.lisp" "defun call-with-gate-results" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/verify-everything.lisp" "defun run-suite-in-child" :COMPUTED
   :ESSENTIAL
   "a suite's SBCL child (%CHILD-COMMAND's argv)")
  ("tools/verify-everything.lisp" "defun run-suite-in-child-retrying" :COMPUTED
   :ESSENTIAL
   "a suite's SBCL child (%CHILD-COMMAND's argv), waited for portably")
  ("tools/verify-everything.lisp" "defun integration-base" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/verify-everything.lisp" "defun report-complement-age" "git"
   :ESSENTIAL
   "git: the subject is a repository — its history, a commit, a hook, the tracked set")
  ("tools/verify-everything.lisp" "defun %home-url-scan" "sh"
   :ABOUT-THE-SCRIPT
   "tools/home-url-scan.sh (the pre-commit hook's scan) is the suite's subject")
  ("tools/verify-everything.lisp" "defun %snapshot-pins" :COMPUTED
   :ABOUT-THE-SCRIPT
   "tools/public-snapshot.sh and git, the publication pins' subject")
  ("tools/wide-compile.lisp" "defun build" "sbcl"
   :ESSENTIAL
   "an SBCL child: a cold compile, or a suite in an image of its own")
  ("tools/xquery-annotate.lisp" "defun render" :COMPUTED
   :OUTSIDE-THE-GATE
   "a render run by hand (Saxon's command line), never in a gate")
  ("xforms/test/fe1-compiler-targets.lisp" "defun fe1-swift-decode" "swiftc"
   :ESSENTIAL
   "an Apple or Swift tool is the oracle (swiftc, osascript, xcrun): a macOS-only cell, skipped where the tool is absent")
  ("xforms/test/fe1-compiler-targets.lisp" "defun fe1-swift-decode" :COMPUTED
   :ESSENTIAL
   "an Apple or Swift tool is the oracle (swiftc, osascript, xcrun): a macOS-only cell, skipped where the tool is absent")
  ("xforms/test/fe1-compiler-targets.lisp" "defun fe1-js-decode" "osascript"
   :ESSENTIAL
   "an Apple or Swift tool is the oracle (swiftc, osascript, xcrun): a macOS-only cell, skipped where the tool is absent")
  ("xforms/test/fe2-orientation.lisp" "defun fe2-unit-cells" "osascript"
   :ESSENTIAL
   "an Apple or Swift tool is the oracle (swiftc, osascript, xcrun): a macOS-only cell, skipped where the tool is absent")
  ("xforms/test/xsw1-swiftui-emitter.lisp" "defun xsw1-run" "nice"
   :EXCEPTION
   "nice and perl's alarm as a time limit around a Swift run: a macOS-only suite this host cannot run, so its Lisp replacement (HARNESS-OS:WAIT-FOR-PROCESS with a timeout) is not made blind")
  ("xforms/test/xsw2-html-emitter.lisp" "defun xsw2-live-run" "osascript"
   :ESSENTIAL
   "an Apple or Swift tool is the oracle (swiftc, osascript, xcrun): a macOS-only cell, skipped where the tool is absent")
  ("xforms/test/xsw2-html-emitter.lisp" "defun xsw2-unit-cells" "osascript"
   :ESSENTIAL
   "an Apple or Swift tool is the oracle (swiftc, osascript, xcrun): a macOS-only cell, skipped where the tool is absent")
  ("xforms/test/xuk1-uikit-emitter.lisp" "defun xuk1-ibtool" "xcrun"
   :ESSENTIAL
   "an Apple or Swift tool is the oracle (swiftc, osascript, xcrun): a macOS-only cell, skipped where the tool is absent")
  ("xforms/test/xuk1-uikit-emitter.lisp" "defun xuk1-ibtool-absent" "xcrun"
   :ESSENTIAL
   "an Apple or Swift tool is the oracle (swiftc, osascript, xcrun): a macOS-only cell, skipped where the tool is absent")
 )

 :posix-only
 (("home-url" "tools/home-url-scan.sh (the pre-commit hook's scan, git grep -P) and tools/public-snapshot.sh (sh, perl) are its subject")
  ("audience-lint" "tools/snapshot-citations.pl (perl) is the subject of its link cells" :cells "link-cells' snapshot-citations cells")
  ("edit-notes" "it drives the real post-commit hook, a shell script, through git")
  ("land" "the land-time block's driver, tools/land-shard.sh, is a shell script; its suites run from Lisp once it has started them")
  ("source-parse" "the pre-commit hook, a shell script, run by git over planted files; its SBCL a #!/bin/sh stub" :cells "run-hook-cells")
  ("dependency-pins" "tools/bootstrap.sh (sh) and tools/quicklisp-pin.pl (perl) are their subject; each cell that runs one skips by name without it (internal record of 2026-12-19)" :cells "+bootstrap-script-cells+, +quicklisp-remap-cells+")
  ("gate-results" "SIGCHLD is POSIX's (Windows has none); the ledger's sed program is tools/play-worktree.sh's own" :cells "sigchld-cells, the PEAK ledger sed cell")
  ("net-http2" "curl, OpenSSL's s_client and nghttp2's tools are driven by sh command lines (internal record of 2026-12-17)" :cells "H3's curl, H4's s_client and curl, H6")
  ("net-http3" "curl over HTTP/3 and caddy are driven by sh command lines, through H6's helpers (internal record of 2026-12-17)" :cells "T3")
  ("xqueryx-tests" "tools/play-worktree.sh's own LEDGER_COUNTS, ASD_REGISTRY and ledger sed programs are their subject" :cells "GH3, Q28, the T6 ledger check")))

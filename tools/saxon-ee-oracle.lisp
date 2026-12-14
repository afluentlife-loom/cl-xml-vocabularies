;;;; saxon-ee-oracle.lisp — real Saxon-EE (schema-aware) as an
;;;; arbitration oracle for schema-aware conformance triage.
;;;;
;;;; WHY A SECOND SAXON PATH. tools/saxon-differential.lisp already
;;;; cross-checks against Saxon, but through SaxonC-HE (the CFFI
;;;; binding in the sibling saxon-xslt system) — Home Edition, which
;;;; cannot do schema validation at all: no xsl:import-schema, no
;;;; validation=/type=, no typed match patterns. It answers the "do
;;;; two processors agree on ordinary XSLT" question; it cannot
;;;; answer "is OUR schema-aware answer right" — for that a
;;;; SCHEMA-AWARE reference is required, which is what this file
;;;; wires up: the Oxygen-patched Saxon-EE jar bundled with the
;;;; Oxygen XML Editor install, licensed via licenses/saxon-license.lic.
;;;;
;;;; WHY THE OXYGEN JAR RATHER THAN A DOWNLOADED ONE. It was already
;;;; on this machine (part of a paid, installed application) rather
;;;; than fetched — the "don't execute files pulled from the
;;;; internet" boundary this project's operating rules draw. It only
;;;; runs off Oxygen's OWN classpath: the jar is patched to depend on
;;;; Oxygen's `ro.sync.basic.util.URLUtil` and friends, so invocation
;;;; below points java at Oxygen's entire lib/ directory (wildcard
;;;; classpath), not just the Saxon jar in isolation. Measured
;;;; 2026-08-21: with only the Saxon+xmlresolver+icu4j jars on the
;;;; classpath, XSLT COMPILATION itself throws NoClassDefFoundError
;;;; before any schema question is even reached.
;;;;
;;;; LICENSE DISCOVERY. Saxon looks up `saxon-license.lic` as a
;;;; CLASSPATH RESOURCE, not a same-directory file — colocating the
;;;; license next to the jar (inside Oxygen's own lib/, which this
;;;; tool must not write into) or in the process's CWD both measured
;;;; as silent no-ops ("No license file found — running with
;;;; licensable features disabled", full EE feature set unavailable
;;;; but no error raised, so a broken license path fails QUIETLY
;;;; unless the banner is read). What works: add licenses/ itself
;;;; (the DIRECTORY, not the jar) as its own classpath entry ahead of
;;;; Oxygen's lib/*, so the .lic file resolves as a resource. Verified
;;;; via the "Using license serial number …" banner line (the serial itself is redacted from the tree and from docs/saxon-ee-answers/, 2026-10-17).
;;;;
;;;; THE LICENSE IS A 30-DAY EVALUATION (ProductCode=EE-EVAL in the
;;;; .lic file itself, issued 2026-08-14 — expires around 2026-09-13).
;;;; EE-AVAILABLE-P will start returning NIL again after that with no
;;;; code change needed here; a replacement .lic file dropped into
;;;; licenses/ is the entire renewal.
;;;;
;;;; OPTIONAL, same convention as saxon-differential.lisp: no JRE, no
;;;; jar, or an expired/missing license all degrade to "oracle
;;;; unavailable" rather than an error — a caller checks
;;;; EE-AVAILABLE-P and falls back to unarbitrated triage when NIL.

;; The command-line invocation (CALL-SAXON, TRANSFORM-OPTIONS,
;; QUERY-OPTIONS, READ-OUTPUT) is tools/saxon-java.lisp's, shared with the
;; Saxon-HE for Java arm since internal record of 2026-11-20; this oracle passes its own java,
;; classpath and `-t'.
(unless (find-package "SAXON-JAVA")
  (load (merge-pathnames "tools/saxon-java.lisp"
                         (asdf:system-source-directory :cl-xml-vocabularies))))

(defpackage #:saxon-ee-oracle
  (:use #:cl)
  (:export #:ee-available-p #:ee-unavailable-reason #:transform
           #:transform-file #:query #:query-file #:banner-line
           #:*java-binary* #:*oxygen-lib-dir*))

(in-package #:saxon-ee-oracle)

(defparameter *java-binary*
  #P"/Applications/Oxygen XML Editor/.install4j/jre.bundle/Contents/Home/bin/java"
  "The JRE bundled with Oxygen — there is no system `java` on this
   machine (confirmed 2026-08-21: `/usr/bin/java` reports no runtime
   installed). Oxygen ships its own, and the Saxon jar below is
   Oxygen's own patched build, so this is not an arbitrary substitute
   — it is the ONLY runtime this specific jar has ever been tested
   against.")

(defparameter *oxygen-lib-dir*
  #P"/Applications/Oxygen XML Editor/lib/"
  "Oxygen's application classpath directory. The Saxon-EE jar here
   (oxygen-patched-saxon-12.jar) references Oxygen-internal classes
   (ro.sync.basic.util.URLUtil and others) that only resolve when the
   WHOLE directory is on the classpath, not just the Saxon jar plus
   its documented Maven dependencies (xmlresolver, icu4j) — see the
   file header for the measured NoClassDefFoundError this avoids.")

(defparameter *license-dir*
  (asdf:system-relative-pathname :cl-xml-vocabularies "licenses/")
  "Directory holding saxon-license.lic. Passed as ITS OWN classpath
   entry (a directory, not a jar) ahead of *OXYGEN-LIB-DIR* — Saxon
   resolves the license as a classpath RESOURCE lookup, not a
   same-directory file check. See file header for what was tried and
   silently failed before this was found.")

(defun classpath-string ()
  (format nil "~a:~a*"
          (namestring *license-dir*)
          (namestring *oxygen-lib-dir*)))

(defvar *ee-ready* :unknown
  "T, NIL, or :UNKNOWN (not probed yet). Cached — the probe shells out
   to a JVM start, not cheap to repeat per call.")

(defvar *ee-unavailable-reason* nil
  "A short string naming why EE-AVAILABLE-P is NIL, once known —
   \"no java binary\", \"no Saxon jar\", \"no license\", or an exit
   status. NIL while still :UNKNOWN or while available.")

(defun ee-unavailable-reason () *ee-unavailable-reason*)

(defun %probe-license ()
  "Run a trivial transform and read Saxon's own banner line to learn
   whether the license actually activated, rather than trusting file
   existence — a present-but-expired or malformed .lic file produces
   no error, only the same silent \"licensable features disabled\"
   degradation an absent one does."
  (unless (probe-file *java-binary*)
    (setf *ee-unavailable-reason* "no java binary at *java-binary*")
    (return-from %probe-license nil))
  (let ((jar (merge-pathnames "oxygen-patched-saxon-12.jar" *oxygen-lib-dir*)))
    (unless (probe-file jar)
      (setf *ee-unavailable-reason* "no Saxon-EE jar under *oxygen-lib-dir*")
      (return-from %probe-license nil)))
  (uiop:with-temporary-file (:pathname src :type "xml")
    (uiop:with-temporary-file (:pathname xsl :type "xsl")
      (with-open-file (s src :direction :output :if-exists :supersede)
        (write-string "<r/>" s))
      (with-open-file (s xsl :direction :output :if-exists :supersede)
        (write-string "<xsl:stylesheet version='3.0' xmlns:xsl='http://www.w3.org/1999/XSL/Transform'><xsl:template match='/'><out/></xsl:template></xsl:stylesheet>" s))
      (multiple-value-bind (output error-output status)
          (uiop:run-program
           (list (namestring *java-binary*) "-cp" (classpath-string)
                 "net.sf.saxon.Transform" "-t"
                 (format nil "-s:~a" (namestring src))
                 (format nil "-xsl:~a" (namestring xsl)))
           :output '(:string :stripped t) :error-output '(:string :stripped t)
           :ignore-error-status t)
        (declare (ignore status))
        (let ((banner (concatenate 'string output " " error-output)))
          (cond
            ((search "Using license serial number" banner) t)
            ((search "No license file found" banner)
             (setf *ee-unavailable-reason* "license present but not activated (expired/malformed?)")
             nil)
            (t
             (setf *ee-unavailable-reason*
                   (format nil "unexpected probe output: ~a"
                           (subseq banner 0 (min 200 (length banner)))))
             nil)))))))

(defun ee-available-p ()
  (when (eq *ee-ready* :unknown)
    (setf *ee-ready* (handler-case (%probe-license) (error (e)
                        (setf *ee-unavailable-reason* (format nil "~a" e))
                        nil))))
  *ee-ready*)

(defun banner-line (stderr-text)
  "The Saxon licence banner line from STDERR-TEXT, or NIL.

   THE CAPTURE DISCIPLINE HANGS ON THIS (docs/saxon-ee-capture-list.md):
   an expired or unresolvable licence degrades SILENTLY to HE — no
   error, licensable features off — so an answer recorded without this
   line may be an unlicensed run frozen as truth. Every run below
   passes `-t` so the banner is always emitted; a recorder must treat
   a NIL banner as a harness artifact, never as an answer.

   The serial number itself is REDACTED (2026-10-17): the line is
   evidence that a licence was used, and the recorders write it into
   tracked answer files, which must not carry the licence's identifier."
  (when stderr-text
    (let* ((prefix "Using license serial number")
           (start (search prefix stderr-text)))
      (when start
        (concatenate 'string prefix " <redacted>"
                     (let* ((rest (+ start (length prefix)))
                            (end (or (position #\Newline stderr-text :start rest)
                                     (length stderr-text)))
                            (serial-end (or (position #\Space stderr-text
                                                      :start (min end (1+ rest)) :end end)
                                            end)))
                       (subseq stderr-text serial-end end)))))))

(defun transform-file (stylesheet-path source-path
                        &key params initial-template (validation "lax") xsd)
  "Run STYLESHEET-PATH over SOURCE-PATH through the real Saxon-EE.
   PARAMS is an alist of (name . value) stylesheet parameters.
   INITIAL-TEMPLATE, when given, invokes `-it:NAME` instead of the
   default `/`-matching entry point — the XSLT30 test corpus's own
   convention (an <xsl:template name=\"main\"> most test-cases use as
   their real entry point; see xslt30-driver.lisp's :initial-template
   handling for where a case names it).

   VALIDATION (`-val:lax|strict`, default \"lax\"; NIL omits the flag
   entirely) controls whether SOURCE-PATH and any document `doc()`
   loads dynamically get schema-validated at all — Saxon does NOT
   validate a loaded document merely because a schema for its
   namespace was xsl:import-schema'd; -val is a separate, global
   switch. Measured 2026-08-21 on validation-2001 (nilled-vs-not
   template dispatch): WITHOUT -val, neither doc() load validates, so
   xsi:nil is never observed, both `element(t:test,t:testType?)` and
   `element(t:test,t:testType)` matching goes the same (wrong) way for
   both inputs, and the oracle would report a false disagreement
   against our engine's (correct) answer. Default \"lax\" reproduces
   what a schema-aware test-case's own `xsl:import-schema` implies is
   in play; pass NIL for a non-schema-aware case to avoid spuriously
   strict-validating a document the test never meant to be checked.

   Returns (values RESULT-STRING NIL BANNER) on success, or (values
   NIL DIAGNOSTIC-STRING BANNER) — Saxon's own stderr — on a raised
   error (schema validity failures, XTSE/XTTE errors and the like all
   land here, exactly the outcomes conformance triage cares about).
   BANNER is the licence banner line (see BANNER-LINE) — `-t` is
   always passed so it is always emitted when the licence activated;
   NIL means the run was NOT licensed and must not be frozen as an
   answer. The -t timing noise also lands in DIAGNOSTIC-STRING; the
   error text is still in there. Does NOT itself check
   EE-AVAILABLE-P — callers should, so an unavailable oracle reads as
   \"skip arbitration\", not a wall of per-case failures."
  ;; The arguments and the run are SAXON-JAVA's (internal record of 2026-11-20): its
  ;; TRANSFORM-OPTIONS says what each one is for.
  (uiop:with-temporary-file (:pathname out :type "xml")
    (multiple-value-bind (result diagnostic stderr)
        (saxon-java:call-saxon *java-binary* (classpath-string) "net.sf.saxon.Transform"
                               (cons "-t" (saxon-java:transform-options
                                           :stylesheet stylesheet-path :out out
                                           :source source-path
                                           :initial-template initial-template
                                           :validation validation :xsd xsd
                                           :params params))
                               out)
      (values result diagnostic (banner-line stderr)))))

(defun query-file (query-path &key source-path params validation)
  "Run the XQuery at QUERY-PATH through the real Saxon-EE
   (net.sf.saxon.Query) — the entry point the capture list's B7
   family (XQuery schema-awareness decision inputs) needs and the
   original oracle never wired. Same classpath, same licence, same
   degradation convention as TRANSFORM-FILE.

   SOURCE-PATH, when given, becomes `-s:` (the query's context item).
   PARAMS is an alist of (name . value) EXTERNAL VARIABLE bindings.
   VALIDATION defaults NIL here, unlike TRANSFORM-FILE's \"lax\" —
   a schema-aware QUERY usually carries its own `import schema` +
   `validate` expressions, and -val would additionally validate the
   -s document, which most B7 probes never load.

   Returns (values RESULT-STRING NIL BANNER) or (values NIL
   DIAGNOSTIC-STRING BANNER), as TRANSFORM-FILE does."
  (uiop:with-temporary-file (:pathname out :type "xml")
    (multiple-value-bind (result diagnostic stderr)
        (saxon-java:call-saxon *java-binary* (classpath-string) "net.sf.saxon.Query"
                               (cons "-t" (saxon-java:query-options
                                           :query query-path :out out
                                           :source source-path :validation validation
                                           :params params))
                               out)
      (values result diagnostic (banner-line stderr)))))

(defun query (query-text &key source-text params validation)
  "String-in convenience wrapper over QUERY-FILE, mirroring TRANSFORM."
  (uiop:with-temporary-file (:pathname xq :type "xq")
    (with-open-file (s xq :direction :output :if-exists :supersede)
      (write-string query-text s))
    (if source-text
        (uiop:with-temporary-file (:pathname src :type "xml")
          (with-open-file (s src :direction :output :if-exists :supersede)
            (write-string source-text s))
          (query-file xq :source-path src :params params :validation validation))
        (query-file xq :params params :validation validation))))

(defun transform (stylesheet-text source-text
                   &key params initial-template (validation "lax"))
  "String-in, string-in convenience wrapper over TRANSFORM-FILE, for
   callers (like the conformance drivers) that already hold the
   stylesheet/source as text rather than a file on disk. See
   TRANSFORM-FILE for what VALIDATION does and why its default isn't
   NIL."
  (uiop:with-temporary-file (:pathname xsl :type "xsl")
    (uiop:with-temporary-file (:pathname src :type "xml")
      (with-open-file (s xsl :direction :output :if-exists :supersede)
        (write-string stylesheet-text s))
      (with-open-file (s src :direction :output :if-exists :supersede)
        (write-string source-text s))
      (transform-file xsl src :params params :initial-template initial-template
                              :validation validation))))

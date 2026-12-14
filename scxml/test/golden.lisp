;;;; scxml/test/golden.lisp — the golden run traces: the corpus the Rust and
;;;; Swift interpreters will be held to, byte for byte, as the scene's golden
;;;; frames hold the scene port (internal record of 2026-11-14; internal record of 2026-11-25's build plan, stage 2).
;;;;
;;;; scxml/test/golden/traces.xml is one <traces> document: a <run> for every
;;;; IRP test this system passes, in manifest order, each with the trace of
;;;; every session the test started, then the census charts that are short
;;;; enough to keep (K3 c, the null data model's In(), a runaway loop under a
;;;; cap of 10). It is a declared release: what a port is credited with is
;;;; what this file, at the SHA-256 +GOLDEN-TRACES-SHA256+ pins, records. A
;;;; change to the algorithm that moves any byte of it reddens the pin, and
;;;; the file is then regenerated (WRITE-GOLDEN-TRACES) in the commit that
;;;; says why.

(in-package #:cl-xml-vocabularies-scxml/test)

(defparameter +golden-traces-sha256+
  "f8a0519ab395b0a72a5de7d35c8b5f29169312880b7c48cffeb4dca9ec3fe224"
  "The SHA-256 of scxml/test/golden/traces.xml as committed (internal record of 2026-11-26 S2:
   153 runs of the IRP suite, three census charts, 168,626 bytes).")

(defun golden-traces-path ()
  (merge-pathnames "test/golden/traces.xml" (asdf:system-source-directory "cl-xml-vocabularies-scxml")))

(defun census-run (name text &key events (limit 2000))
  "The traces of one census chart's run, as a <run> named NAME."
  (let ((host (make-statechart-host :macrostep-limit limit)))
    (handler-case
        (let ((session (start-scxml host (read-scxml text))))
          (run-until-idle host)
          (dolist (e events) (send-event session e) (run-until-idle host)))
      (macrostep-limit-exceeded () nil))
    (host-trace-xml host name)))

(defparameter +null-in-chart+
  (chart-text "<parallel id='p'><state id='ps0'><transition cond=\"In('ps1')\" target='pass'/></state><state id='ps1'/></parallel><final id='pass'/>"
              :initial "p" :datamodel "null")
  "The null data model's In(), for the golden corpus.")

(defun emit-golden-traces (&optional suite-results)
  "The golden corpus's text: SUITE-RESULTS' traces (RUN-W3C-SUITE's), or a
   fresh run of the suite's, then the census charts'."
  (let ((results (or suite-results (run-w3c-suite))))
    (with-output-to-string (out)
      (format out "<?xml version=\"1.0\" encoding=\"UTF-8\"?>~%<traces xmlns=\"~a\">~%" +trace-namespace-uri+)
      (dolist (r results)
        (when (fifth r) (write-string (fifth r) out)))
      (write-string (census-run "census-K3c" +content-order+ :events '("e")) out)
      (write-string (census-run "census-null-in" +null-in-chart+) out)
      (write-string (census-run "census-K3d-cap-10" +runaway+ :limit 10) out)
      (format out "</traces>~%"))))

(defun write-golden-traces (&optional (text (emit-golden-traces)))
  "Write the golden corpus (regeneration, in a commit that says why); its SHA-256."
  (let ((path (golden-traces-path)))
    (ensure-directories-exist path)
    (with-open-file (s path :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text s))
    (sha256-hex text)))

(defun sha256-hex (text)
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence :sha256 (sb-ext:string-to-octets text :external-format :utf-8))))

(defun trace-schema-failure (text)
  "NIL when TEXT is valid against scxml/schema/scxml-trace.rnc, else the
   first failure's message (or why TEXT could not be read)."
  (handler-case
      ;; the compact-syntax compiler is not exported; the XForms suites reach it the same way
      (let ((grammar (cl-xml-vocabularies/relaxng::compile-compact (uiop:read-file-string (trace-grammar-path))))
            (root (nav:document-element (nav:parse-xml text))))
        (multiple-value-bind (ok failure) (cl-xml-vocabularies/relaxng:validate grammar root)
          (if ok nil (or (getf failure :message) "invalid"))))
    (error (e) (format nil "unreadable: ~a" e))))

(defun emission-or-failure (suite-results)
  "EMIT-GOLDEN-TRACES' text, or, when the emission signals, a text that
   says so: a failure there fails the golden checks rather than the suite's
   runner (internal record of 2026-11-26 S3: under F3 a raw error from the cap ended the image)."
  (handler-case (emit-golden-traces suite-results)
    (error (e) (format nil "golden emission failed: ~a" e))))

(defun test-golden-traces (suite-results)
  "The corpus emitted from SUITE-RESULTS and emitted afresh are the same
   bytes, the bytes of the committed file, whose SHA-256 is the pin; it is
   valid against the trace schema."
  (format t "~&  -- the golden run traces --~%")
  (let* ((first (emission-or-failure suite-results))
         (second (emission-or-failure nil))
         (path (golden-traces-path))
         (committed (and (probe-file path) (uiop:read-file-string path :external-format :utf-8))))
    (check "golden: two emissions are byte-identical" t (string= first second))
    (check "golden: the emission is the committed file" t (and committed (string= first committed)))
    (check "golden: the committed file's SHA-256 is the pin" +golden-traces-sha256+
           (and committed (sha256-hex committed)))
    (check "golden: valid against scxml-trace.rnc" nil (trace-schema-failure first))
    (check "golden: K3 c's run lists b1's transition before p's" t
           (and (search "<transition source=\"b1\"" first)
                (< (search "<transition source=\"b1\"" first :start2 (search "census-K3c" first))
                   (search "<transition source=\"p\"" first :start2 (search "census-K3c" first)))))))

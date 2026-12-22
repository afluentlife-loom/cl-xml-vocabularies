;;;; http3/test/judges.lisp — the outside judges (internal record of 2026-12-19): h2spec against
;;;; this side's HTTP/2 server in the clear (prior knowledge, RFC 9113 §3.3)
;;;; and h3spec against its HTTP/3 server, each the release binary where it
;;;; is found (CXV_H2SPEC or CXV_H3SPEC; else ~/play/tools/h2spec/h2spec and
;;;; ~/play/tools/h3spec/h3spec-linux-x86_64, where internal record of 2026-12-19 put them; else
;;;; h2spec or h3spec as PROGRAM finds it). A judge absent is a counted,
;;;; named skip. Each case is a cell, its verdict expected by
;;;; judges-expected.sexp (generated from internal record of 2026-12-19's kept runs): to pass,
;;;; booked to an open finding of internal record of 2026-12-19's record, or skipped (h3spec's
;;;; 0-RTT case: this server takes no 0-RTT). h2spec over TLS is a named skip:
;;;; h2spec 2.6.0 offers TLS 1.0 to 1.2 only and this server speaks TLS 1.3
;;;; alone, which RFC 9113 §9.2 allows (internal record of 2026-12-19 F1). A case to pass that
;;;; fails in h3spec's full run is run once more alone, said: internal record of 2026-12-19 F2
;;;; (a client whose port a connection the server still holds had) fails
;;;; about one connection in a hundred on a host with few ephemeral ports.

(in-package #:cl-xml-vocabularies/net-http3-test)

(defparameter *judges-ports* '(:h2c 4490 :h3 4492)
  "internal record of 2026-12-19's ports, used by no other suite: HTTP/2 in the clear (TCP) and
HTTP/3 (UDP).")

(defun judge-program (variable home-path name)
  "A judge's path: VARIABLE's value when it names a file, else HOME-PATH
under the home directory when it exists, else NAME as PROGRAM finds it; NIL
if none."
  (let ((given (uiop:getenv variable))
        (home (merge-pathnames home-path (user-homedir-pathname))))
    (cond ((and given (plusp (length given)) (probe-file given)) given)
          ((probe-file home) (uiop:native-namestring home))
          (t (program name)))))

(defun judges-expected ()
  "judges-expected.sexp's cases: (values H2SPEC H3SPEC), each a list of
(ID-OR-GROUP NAME VERDICT [FINDING])."
  ;; the system's static file, where its :PATHNAME puts it (not under the
  ;; .asd's own directory, where SYSTEM-RELATIVE-PATHNAME looks)
  (with-open-file (in (asdf:component-pathname
                       (asdf:find-component "cl-xml-vocabularies/net-http3-test" '("test" "judges-expected.sexp")))
                      :external-format :utf-8)
    (let ((*read-eval* nil) (*package* (find-package '#:keyword)))
      (let ((h2spec (read in)) (h3spec (read in)))
        (values (rest h2spec) (rest h3spec))))))

(defun judge-cell (judge label verdict finding got)
  "The cell for one case LABEL of JUDGE, its expected VERDICT (:pass,
:booked or :skip) and GOT (:pass, :fail or :absent): a check that it passed,
booked to internal record of 2026-12-19's FINDING when VERDICT is :booked; a skip for :skip."
  (let ((name (format nil "~a: ~a" judge label)))
    (ecase verdict
      (:skip (skip name "internal record of 2026-12-19: this server takes no 0-RTT, so h3spec leaves the case pending"))
      (:booked (let ((selvedge-quic-test:*booking* (format nil "internal record of 2026-12-19 ~a" finding)))
                 (check name :pass got)
                 (when (eq got :pass)
                   (format t "~&       booked to internal record of 2026-12-19 ~a, and passing: the finding can close~%" finding))))
      (:pass (check name :pass got)))))

(defun h2spec-verdicts (h2spec port)
  "H2SPEC run against 127.0.0.1:PORT in the clear (prior knowledge), its
JUnit report read: a list of (ID NAME VERDICT), ID h2spec's own (the
section's package and the case's place in it, \"generic/2/1\"), VERDICT
:pass or :fail, in h2spec's order."
  (uiop:with-temporary-file (:pathname report :type "xml")
    (uiop:run-program (list h2spec "-h" "127.0.0.1" "-p" (princ-to-string port) "-o" "3"
                            "-j" (uiop:native-namestring report))
                      :output nil :error-output nil :ignore-error-status t)
    (let ((document (cl-xml-vocabularies/dom:parse-xml
                     (coerce (uiop:read-file-string report :external-format :utf-8) '(simple-array character (*))))))
      (loop for row in (let ((rows (xpath "for $c in //testcase
                                           return string-join(($c/@package || '/' || count($c/preceding-sibling::testcase) + 1,
                                                               $c/@classname,
                                                               if ($c/(failure | error)) then 'fail' else 'pass'),
                                                              codepoints-to-string(9))"
                                          document)))
                         (if (listp rows) rows (list rows)))
            collect (destructuring-bind (id name verdict) (uiop:split-string row :separator '(#\Tab))
                      (list id name (if (string= verdict "pass") :pass :fail)))))))

(defun check-h2spec (expected)
  "h2spec against the HTTP/2 server in the clear, each case of EXPECTED a
cell; the cases it ran, the ones EXPECTED names. Over TLS, a named skip
(internal record of 2026-12-19 F1)."
  (let ((h2spec (judge-program "CXV_H2SPEC" "play/tools/h2spec/h2spec" "h2spec")))
    (if (not h2spec)
        (skip "h2spec against the HTTP/2 server" "no h2spec")
        (let* ((port (getf *judges-ports* :h2c))
               (server (h2:start-http2-server 'selvedge-http2-test::echo-handler :port port))
               (got (unwind-protect (h2spec-verdicts h2spec port)
                      (h2:stop-http2-server server))))
          (check "h2spec: the cases it ran, the ones judges-expected.sexp names, in its order"
                 (mapcar #'first expected) (mapcar #'first got))
          (loop for (id name verdict finding) in expected
                do (judge-cell "h2spec" (format nil "~a ~a" id name) verdict finding
                               (or (third (find id got :key #'first :test #'string=)) :absent)))))
    (skip "h2spec over TLS against the HTTP/2 server"
          "internal record of 2026-12-19 F1: h2spec 2.6.0 offers TLS 1.0 to 1.2 only; this server speaks TLS 1.3 alone (RFC 9113 §9.2 allows it)")))

(defun h3spec-verdicts (h3spec port &rest options)
  "H3SPEC run against 127.0.0.1:PORT (the server's certificate not
verified, its own self-signed one) with OPTIONS: a list of (GROUP CASE
VERDICT), GROUP \"QUIC servers\" or \"HTTP/3 servers\", VERDICT :pass,
:fail or :pending, read from its report's case lines (each ends in a mark,
U+2714, U+2718 or U+2010) before its \"Failures:\"."
  (let ((report (uiop:run-program (list* h3spec "127.0.0.1" (princ-to-string port) "-n" options)
                                  :output :string :error-output nil :ignore-error-status t
                                  :external-format :utf-8))
        (marks (list (cons (code-char #x2714) :pass) (cons (code-char #x2718) :fail) (cons (code-char #x2010) :pending)))
        (group nil) (verdicts '()))
    (dolist (line (uiop:split-string report :separator '(#\Newline)) (nreverse verdicts))
      (cond ((string= line "Failures:") (return (nreverse verdicts)))
            ((member line '("QUIC servers" "HTTP/3 servers") :test #'string=) (setf group line))
            ((and group (> (length line) 6) (string= (subseq line 0 2) "  ")
                  (char= (char line (- (length line) 3)) #\[) (char= (char line (1- (length line))) #\])
                  (assoc (char line (- (length line) 2)) marks))
             (push (list group (string-trim " " (subseq line 0 (- (length line) 4)))
                         (cdr (assoc (char line (- (length line) 2)) marks)))
                   verdicts))))))

(defun check-h3spec (expected)
  "h3spec against the HTTP/3 server, its 0-RTT case left out (-s 0-RTT),
each case of EXPECTED a cell; the cases it ran, the ones EXPECTED names but
the skipped. A case EXPECTED to pass that failed in the full run is run
once more alone, and said (internal record of 2026-12-19 F2)."
  (let ((h3spec (judge-program "CXV_H3SPEC" "play/tools/h3spec/h3spec-linux-x86_64" "h3spec")))
    (if (not h3spec)
        (skip "h3spec against the HTTP/3 server" "no h3spec")
        (let* ((port (getf *judges-ports* :h3))
               (server (start-http3-server 'selvedge-http2-test::echo-handler :port port)))
          (unwind-protect
               (let ((got (h3spec-verdicts h3spec port "-s" "0-RTT")))
                 (check "h3spec: the cases it ran, the ones judges-expected.sexp names but the skipped, in its order"
                        (loop for (group case verdict) in expected
                              unless (eq verdict :skip) collect (list group case))
                        (mapcar (lambda (g) (list (first g) (second g))) got))
                 (loop for (group case verdict finding) in expected
                       for seen = (or (third (find-if (lambda (g) (and (string= (first g) group) (string= (second g) case)))
                                                      got))
                                      :absent)
                       do (when (and (eq verdict :pass) (eq seen :fail))
                            (let ((alone (third (first (h3spec-verdicts h3spec port "-m" (format nil "/~a/~a/" group case))))))
                              (format t "~&       ~a: failed in the full run, ~(~a~) alone (internal record of 2026-12-19 F2)~%" case alone)
                              (setf seen (or alone :absent))))
                          (judge-cell "h3spec" (format nil "~a / ~a" group case) verdict finding seen)))
            (stop-http3-server server :grace 0))))))

(defun run-judges ()
  "The outside judges (internal record of 2026-12-19): h2spec and h3spec against this side's
servers. Return the number passed and the number failed; skips and booked
failures are in *RESULTS*."
  (setf *results* '())
  (multiple-value-bind (h2spec h3spec) (judges-expected)
    (dolist (part (list (lambda () (check-h2spec h2spec)) (lambda () (check-h3spec h3spec))))
      (handler-case (funcall part)
        (error (e) (push nil *results*) (format t "~&  x  ~a~%" e)))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&Judges: ~d tests: ~d passed, ~d failed, ~d booked, ~d skipped~%"
            (+ passed failed) passed failed (count :booked *results*) (count :skip *results*))
    (values passed failed)))

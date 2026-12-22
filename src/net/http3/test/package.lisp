;;;; http3/test/package.lisp

(defpackage #:cl-xml-vocabularies/net-http3-test
  ;; its names before internal record of 2026-12-17 (2026-12-17) and before 2026-10-26, kept for
  ;; a transition
  (:nicknames #:cl-selvedge-http3-test #:selvedge-http3-test)
  (:use #:cl #:selvedge-http3)
  (:local-nicknames (#:http #:selvedge-http) (#:h2 #:selvedge-http2) (#:q #:selvedge-quic) (#:h3 #:selvedge-http3))
  (:import-from #:selvedge-quic #:octets #:hex-octets #:octets-hex)
  (:import-from #:selvedge-quic-test #:check #:*results* #:semantic #:semantic-value #:xpath #:xpath-string
                #:skip #:program #:openssl-3)
  (:export #:run-t1 #:run-t2 #:run-t3 #:run-names #:run-judges))

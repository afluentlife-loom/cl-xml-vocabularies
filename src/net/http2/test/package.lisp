;;;; http2/test/package.lisp

(defpackage #:cl-xml-vocabularies/net-http2-test
  ;; its names before internal record of 2026-12-17 (2026-12-17) and before 2026-10-26, kept for
  ;; a transition
  (:nicknames #:cl-selvedge-http2-test #:selvedge-http2-test)
  (:use #:cl #:selvedge-http2)
  ;; H8 runs data/http2-stream-states.scxml in the engine's SCXML (internal record of 2026-12-19)
  (:local-nicknames (#:http #:selvedge-http)
                    (#:scxml #:cl-xml-vocabularies-scxml)
                    (#:sc #:cl-xml-vocabularies-scxml/core))
  (:import-from #:selvedge-quic #:octets #:hex-octets #:octets-hex)
  (:import-from #:selvedge-quic-test #:check #:*results* #:semantic #:semantic-value #:xpath #:xpath-string
                #:skip #:program #:openssl-3 #:live-network-p #:mac-swift-p))

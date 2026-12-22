;;;; http3/src/package.lisp

(defpackage #:cl-xml-vocabularies/net-http3
  ;; its names before internal record of 2026-12-17 (2026-12-17) and before 2026-10-26, kept for
  ;; a transition
  (:nicknames #:cl-selvedge-http3 #:selvedge-http3)
  (:use #:cl)
  (:import-from #:selvedge-quic #:octets #:hex-octets #:octets-hex)
  ;; the transport is selvedge-quic's; requests and responses selvedge-http's;
  ;; QPACK's integers, strings and Huffman code HPACK's, in selvedge-http2
  (:local-nicknames (#:q #:selvedge-quic) (#:http #:selvedge-http) (#:h2 #:selvedge-http2))
  (:export
   ;; QPACK, RFC 9204
   #:+qpack-static-table+ #:+qpack-errors+ #:qpack-error #:qpack-error-code #:qpack-error-reason
   #:encode-qpack-string #:decode-qpack-string
   #:make-qpack-table #:table-capacity #:table-size #:table-dropped #:table-entries #:insert-count
   #:dynamic-entry
   #:make-qpack-decoder #:qpack-decoder-table #:qpack-decoder-blocked
   #:decoder-receive-encoder-stream #:decode-field-section #:decoder-cancel-stream #:decoder-instructions
   #:make-qpack-encoder #:qpack-encoder-table #:qpack-encoder-known-received
   #:encoder-set-capacity #:encoder-insert #:encoder-duplicate #:encode-field-section
   #:encoder-receive-decoder-stream #:entry-references
   ;; HTTP/3, RFC 9114: frames, settings, errors
   #:+h3-frame-types+ #:+h3-reserved-frame-types+ #:+h3-stream-types+ #:+h3-settings+
   #:+h3-reserved-settings+ #:+h3-errors+ #:h3-code #:h3-error #:h3-error-code #:h3-error-stream-id
   #:h3-error-reason #:encode-h3-frame #:read-h3-frame #:encode-settings #:decode-settings
   ;; the server and the client
   #:start-http3-server #:stop-http3-server #:http3-server-goaway #:http3-server-endpoint
   #:http3-connect #:http3-close #:http3-reprioritize #:http3-client-connection #:http3-client-endpoint))

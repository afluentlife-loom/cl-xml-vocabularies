;;;; http2/src/package.lisp

(defpackage #:cl-xml-vocabularies/net-http2
  ;; its names before internal record of 2026-12-17 (2026-12-17) and before 2026-10-26, kept for
  ;; a transition
  (:nicknames #:cl-selvedge-http2 #:selvedge-http2)
  (:use #:cl)
  (:import-from #:selvedge-quic #:octets #:hex-octets #:octets-hex)
  ;; TLS's pieces are selvedge-quic's (quic/src/tls.lisp, crypto.lisp)
  ;; requests and responses are selvedge-http's (http/src/messages.lisp)
  (:local-nicknames (#:q #:selvedge-quic) (#:http #:selvedge-http))
  (:export
   ;; HPACK, RFC 7541
   #:+static-table+ #:+huffman-codes+ #:hpack-error
   #:encode-hpack-integer #:decode-hpack-integer
   #:huffman-encode #:huffman-decode #:huffman-length
   #:make-hpack-context #:hpack-context-size #:hpack-context-max-size #:hpack-context-entries
   #:hpack-encode #:hpack-decode #:field-size #:change-max-size
   ;; frames, RFC 9113 §4, §6, §7
   #:+http2-errors+ #:+settings+ #:+http2-frame-layouts+ #:+setting+ #:+client-preface+
   #:http2-error #:http2-error-code #:http2-error-stream #:http2-error-reason #:http2-fail
   #:frame-layout #:frame-type-code #:frame-type #:decode-http2-frame #:encode-http2-frame
   ;; a server's connection, RFC 9113 §3-8; over TCP
   #:make-server-connection #:*server-settings* #:http2-receive #:take-output
   #:http2-connection-closed #:http2-connection-log
   #:start-http2-server #:stop-http2-server #:http2-server-port #:http2-server-log
   ;; TLS 1.3 over TCP, RFC 8446
   #:make-tls-server #:tls-receive #:tls-send #:tls-take-output #:tls-close #:tls-failure
   #:tls-session-state #:tls-session-protocol #:tls-session-log
   ;; the client's side: TLS, HTTP/2, over TCP; APNs
   #:make-tls-client #:make-http2-client #:http2-request #:http2-response #:http2-client-receive
   #:http2-send #:http2-message #:http2-reprioritize
   ;; priorities, RFC 9218 §2.1, §7.1
   #:+priority-settings+
   #:client-take-output #:http2-client-closed #:http2-client-goaway
   #:open-http2-link #:http2-link-fetch #:close-http2-link
   #:open-http2-concurrent-link #:close-http2-concurrent-link #:http2-concurrent-link
   #:base64url-encode #:base64url-decode #:es256-sign #:es256-verify #:jwt-es256
   #:make-apns-provider #:provider-token #:apns-fields #:apns-reason #:apns-push))

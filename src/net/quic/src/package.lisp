;;;; quic/src/package.lisp

(defpackage #:cl-xml-vocabularies/net-quic
  ;; its names before internal record of 2026-12-17 (2026-12-17) and before 2026-10-26, kept for
  ;; a transition
  (:nicknames #:cl-selvedge-quic #:selvedge-quic)
  (:use #:cl)
  (:export
   ;; octets
   #:octets #:hex-octets #:octets-hex #:octets-integer #:integer-octets
   ;; variable-length integers, RFC 9000 §16
   #:encode-varint #:decode-varint #:varint-length
   ;; packet numbers, RFC 9000 §17.1
   #:packet-number-length #:decode-packet-number
   ;; key derivation and AEADs
   #:hkdf-extract #:hkdf-expand #:hkdf-expand-label
   #:chacha20-block #:aead-seal #:aead-open
   ;; packet protection, RFC 9001 §5
   #:initial-secrets #:derive-packet-keys #:packet-keys #:packet-keys-key #:packet-keys-iv
   #:packet-keys-hp #:packet-keys-ku #:packet-nonce #:header-protection-mask
   #:long-header-pn-offset #:protect-packet #:unprotect-packet #:retry-integrity-tag
   ;; RFC 9000 §1.3's notation; errors, RFC 9000 §11 and RFC 9000 §20
   #:decode-layout #:encode-layout #:quic-error #:quic-error-code #:quic-error-frame-type
   #:quic-error-reason #:transport-error-code #:transport-error-name
   ;; frames, RFC 9000 §12.4 and §19, RFC 9221 §4
   #:decode-frame #:decode-frames #:encode-frame #:encode-frames #:frame-permitted-p
   #:check-frames-permitted #:ack-ranges #:ack-frame #:crypto-frame #:stream-frame
   ;; packets, RFC 9000 §17 and §12.2
   #:packet-type #:packet-bounds #:datagram-packets #:decode-packet-header #:encode-packet-header
   #:long-header #:short-header #:version-negotiation-packet
   ;; transport parameters, RFC 9000 §18
   #:decode-transport-parameters #:encode-transport-parameters
   ;; TLS 1.3, RFC 8446
   #:read-handshake-messages #:handshake-message #:read-client-hello #:read-server-hello #:server-hello
   #:extension #:make-key-schedule #:early-secret #:handshake-secrets #:application-secrets
   #:schedule-early #:schedule-handshake #:schedule-master #:schedule-client-handshake
   #:schedule-server-handshake #:schedule-client-application #:schedule-server-application
   #:schedule-exporter #:derive-secret #:finished-verify-data
   #:x25519 #:x25519-public-key #:x25519-shared-secret #:ecdsa-p256-sign #:ecdsa-p256-verify
   ;; a server's connection, RFC 9001; its endpoint
   #:make-connection #:receive-datagram #:conn-log #:conn-state #:conn-closed #:*alpn*
   #:start-endpoint #:stop-endpoint #:endpoint-connections #:endpoint-log
   ;; streams, RFC 9000 §2 and §3
   #:make-quic-stream #:stream-receive #:stream-write #:stream-frame-to-send #:stream-type-name
   #:connection-write #:echo #:conn-streams
   ;; datagrams, RFC 9221
   #:connection-send-datagram #:echo-datagram
   ;; an application on an endpoint
   #:endpoint-send #:conn-close-handler #:conn-rtt #:rtt-smoothed #:conn-control #:idle-out #:endpoint-peer
   ;; a client's connection (RFC 9001), and what an application protocol
   ;; over QUIC needs: its ALPN, its own streams, resets and closes
   #:make-client-connection #:connect-endpoint #:close-connection #:endpoint-lock #:endpoint-alpn
   #:conn-role #:conn-alpn #:conn-protocol #:conn-application-state #:conn-close-reason #:conn-reset-handler
   #:conn-stream-handler #:conn-client-parameters #:open-local-stream #:connection-reset-stream
   #:connection-stop-sending #:application-error #:certificate-signature-valid-p #:conn-scheduler
   #:conn-ready-handler #:stream-initiator #:stream-bidirectional-p))

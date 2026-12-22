;;;; http2/test/h4.lisp — H4: TLS 1.3 over TCP (RFC 8446's record layer)
;;;; against RFC 8448's trace, read from its semantic form: the record keys
;;;; of a traffic secret, the server's protected records written byte for
;;;; byte, the client's read; the alerts each malformed record earns; and
;;;; HTTP/2 over it against OpenSSL, curl and URLSession, ALPN "h2".

(in-package #:cl-selvedge-http2-test)

(defun trace-value (actor action name)
  "RFC 8448 §3's value NAME of ACTOR's step ACTION, its octets (Q3's
reader)."
  (selvedge-quic-test::trace-value actor action name))

(defun traffic-secret (label)
  "RFC 8448 §3's traffic secret LABEL (\"s hs traffic\")."
  (trace-value "server" (format nil "derive secret \"tls13 ~a\"" label) "expanded"))

(defun check-record-keys ()
  (check "RFC 8446 §7.3, RFC 8448 §3: the record keys of the server's handshake traffic secret, and of the client's application traffic secret, are the trace's"
         (list (trace-value "server" "derive write traffic keys for handshake data" "key expanded")
               (trace-value "server" "derive write traffic keys for handshake data" "iv expanded")
               (trace-value "client" "derive write traffic keys for application data" "key expanded")
               (trace-value "client" "derive write traffic keys for application data" "iv expanded"))
         (let ((server (selvedge-http2::record-keys (traffic-secret "s hs traffic")))
               (client (selvedge-http2::record-keys (traffic-secret "c ap traffic"))))
           (list (selvedge-http2::record-keys-key server) (selvedge-http2::record-keys-iv server)
                 (selvedge-http2::record-keys-key client) (selvedge-http2::record-keys-iv client)))))

(defun check-records ()
  "RFC 8448 §3's server sends three handshake records: the ServerHello in
the clear (step 13), its EncryptedExtensions to Finished (step 20) and a
NewSessionTicket (step 50); the last two protected, as are the
application data and alerts after."
  (flet ((traced (actor action name &optional (occurrence 1))
           (selvedge-quic-test::trace-value actor action name :occurrence occurrence)))
    (let ((session (selvedge-http2::%make-tls-session)))
      (setf (selvedge-http2::tls-session-tx session) (selvedge-http2::record-keys (traffic-secret "s hs traffic")))
      (selvedge-http2::write-record session 22 (traced "server" "send handshake record" "payload" 2))
      (check "RFC 8446 §5.2, RFC 8448 §3: the server's EncryptedExtensions to Finished, protected under its handshake keys, are the trace's record byte for byte"
             (traced "server" "send handshake record" "complete record" 2)
             (tls-take-output session)))
    (let ((session (selvedge-http2::%make-tls-session)))
      (setf (selvedge-http2::tls-session-tx session) (selvedge-http2::record-keys (traffic-secret "s ap traffic")))
      (selvedge-http2::write-record session 22 (traced "server" "send handshake record" "payload" 3))
      (let ((ticket (tls-take-output session)))
        (selvedge-http2::write-record session 23 (traced "server" "send application_data record" "payload"))
        (check "RFC 8446 §5.3, RFC 8448 §3: under the server's application keys, its NewSessionTicket (sequence 0) and its application data (sequence 1) are the trace's records"
               (list (traced "server" "send handshake record" "complete record" 3)
                     (traced "server" "send application_data record" "complete record"))
               (list ticket (tls-take-output session))))
      (setf (selvedge-http2::tls-session-rx session) (selvedge-http2::record-keys (traffic-secret "c ap traffic"))
            (selvedge-http2::tls-session-state session) :connected)
      (let ((application (tls-receive session (traced "client" "send application_data record" "complete record"))))
        (tls-receive session (traced "client" "send alert record" "complete record"))
        (check "RFC 8446 §5.2, RFC 8446 §6.1, RFC 8448 §3: the client's application data read from its record; its close_notify answered with the server's own, which is the trace's record (sequence 2), and the session closed"
               (list (traced "client" "send application_data record" "payload")
                     (traced "server" "send alert record" "complete record") :closed)
               (list application (tls-take-output session) (selvedge-http2::tls-session-state session)))))))

(defun test-certificate ()
  "A P-256 key and a self-signed certificate for it: (CERTIFICATE . KEY)."
  (let ((key (selvedge-quic::random-octets 32)))
    (cons (selvedge-quic::self-signed-certificate key) key)))

(defun check-client-hello ()
  (let* ((credentials (test-certificate))
         (hello (trace-value "client" "send handshake record" "complete record"))
         (session (selvedge-http2::make-tls-server (car credentials) (cdr credentials)))
         (empty (tls-receive session hello))
         (out (tls-take-output session))
         (first-length (selvedge-quic:octets-integer out :start 3 :end 5)))
    (check "RFC 8446 §4.1.3, RFC 8448 §3: the trace's ClientHello answered: a ServerHello in a record in the clear, then protected records (no change_cipher_spec, the client sent no session ID), no application data, the session awaiting the client's Finished, no protocol agreed (the client offered no ALPN)"
           (list 22 2 23 0 :wait-finished nil)
           (list (aref out 0) (aref out 5) (aref out (+ 5 first-length)) (length empty)
                 (selvedge-http2::tls-session-state session) (selvedge-http2::tls-session-protocol session)))))

(defun tls-refusal (session octets)
  "The alert SESSION sends receiving OCTETS, by name, read from its log, or
:NONE when it stays open."
  (tls-receive session octets)
  (if (eq (selvedge-http2::tls-session-state session) :closed)
      (let ((note (first (selvedge-http2::tls-session-log session))))
        (subseq note 4 (position #\: note)))
      :none))

(defun check-tls-refusals ()
  (flet ((connected ()
           (let ((session (selvedge-http2::%make-tls-session :state :connected)))
             (setf (selvedge-http2::tls-session-rx session) (selvedge-http2::record-keys (traffic-secret "c ap traffic"))
                   (selvedge-http2::tls-session-tx session) (selvedge-http2::record-keys (traffic-secret "s ap traffic")))
             session))
         (fresh ()
           (let ((credentials (test-certificate)))
             (selvedge-http2::make-tls-server (car credentials) (cdr credentials))))
         (hello-with (old new)
           ;; the trace's ClientHello record with one run of octets changed
           (let* ((hex (octets-hex (trace-value "client" "send handshake record" "complete record")))
                  (at (search old hex)))
             (hex-octets (concatenate 'string (subseq hex 0 at) new (subseq hex (+ at (length old))))))))
    (let ((tampered (copy-seq (selvedge-quic-test::trace-value "client" "send application_data record" "complete record"))))
      (setf (aref tampered (1- (length tampered))) (logxor 1 (aref tampered (1- (length tampered)))))
      (check "RFC 8446 §5.2: a record that does not authenticate bad_record_mac; RFC 8446 §5.1: one over 2^14 and 256 octets record_overflow; RFC 8446 §5: change_cipher_spec once connected, and application data in the clear, unexpected_message"
             (list "bad_record_mac" "record_overflow" "unexpected_message" "unexpected_message")
             (list (tls-refusal (connected) tampered)
                   (tls-refusal (connected) (octets 23 3 3 (selvedge-quic:integer-octets 16641 2)))
                   (tls-refusal (connected) (octets 20 3 3 0 1 1))
                   (tls-refusal (fresh) (octets 23 3 3 0 1 0)))))
    (check "RFC 8446 §4.2.1: a ClientHello offering only TLS 1.2 in supported_versions protocol_version; RFC 8446 §4: a handshake message other than a ClientHello first unexpected_message"
           (list "protocol_version" "unexpected_message")
           (list (tls-refusal (fresh) (hello-with "002b0003020304" "002b0003020303"))
                 (let ((finished (selvedge-quic:handshake-message :finished (selvedge-quic::make-octets 32))))
                   (tls-refusal (fresh) (octets 22 3 3 (selvedge-quic:integer-octets (length finished) 2) finished)))))))

(defun interop-client ()
  "The URLSession client, compiled into the temporary directory (once per
source)."
  (let* ((source (merge-pathnames "test/interop/client.swift" (selvedge-quic-test::system-directory "cl-xml-vocabularies/net-http2")))
         (binary (merge-pathnames (format nil "selvedge-http2-client-~a"
                                          (subseq (selvedge-quic-test::file-sha256 source) 0 12))
                                  (uiop:temporary-directory))))
    (unless (probe-file binary)
      (uiop:run-program (list "swiftc" "-O" (uiop:native-namestring source) "-o" (uiop:native-namestring binary))
                        :error-output :string))
    binary))

(defun check-tls-interop ()
  (let* ((server (start-http2-server 'echo-handler :tls (test-certificate)))
         (port (http2-server-port server))
         (url (format nil "https://127.0.0.1:~d" port)))
    (unwind-protect
         (progn
           ;; s_client is run by the shell: a POSIX host's
           (let ((openssl (and (harness-os:posix-host-p) (openssl-3))))
             (if (not openssl)
                 (skip "OpenSSL's s_client, and its HelloRetryRequest" "no OpenSSL 3, or no POSIX shell")
                 (flet ((s-client (&rest options)
                          (uiop:run-program (list "sh" "-c" (format nil "echo | ~a s_client -connect 127.0.0.1:~d -tls1_3 -alpn h2~{ ~a~} 2>&1"
                                                                    openssl port options))
                                            :output :string :ignore-error-status t)))
                   (let ((output (s-client)))
                     (check "RFC 8446, RFC 7301: OpenSSL's s_client completes a TLS 1.3 handshake, TLS_AES_128_GCM_SHA256, ALPN h2"
                            (list t t t)
                            ;; the version: "Protocol: TLSv1.3" in a later
                            ;; OpenSSL's summary; 3.0 prints it only on its
                            ;; "New, TLSv1.3, Cipher is ..." line (its session
                            ;; block waits for a ticket this server never sends)
                            (list (and (cl-ppcre:scan "Protocol\\s*: TLSv1\\.3|New, TLSv1\\.3," output) t)
                                  (and (search "Cipher is TLS_AES_128_GCM_SHA256" output) t)
                                  (and (search "ALPN protocol: h2" output) t))))
                   (let ((output (s-client "-groups P-256:X25519")))
                     (sleep 0.3)
                     (check "RFC 8446 §4.1.4: OpenSSL sharing only a P-256 key (it takes x25519 too) is asked again by a HelloRetryRequest, and the handshake completes, TLS 1.3, ALPN h2"
                            (list t t t)
                            (list (and (cl-ppcre:scan "Protocol\\s*: TLSv1\\.3|New, TLSv1\\.3," output) t)
                                  (and (search "ALPN protocol: h2" output) t)
                                  (and (find-if (lambda (log) (find "no x25519 key share: a HelloRetryRequest for one" log :test #'equal))
                                                (http2-server-log server))
                                       t)))))))
           ;; CURL runs it by the shell: a POSIX host's
           (if (not (and (harness-os:posix-host-p) (program "curl")))
               (skip "curl over TLS" "no curl, or no POSIX shell")
               (check "RFC 9113 §3.2: curl over TLS, ALPN h2: a GET answered as HTTP/2"
                      "GET /tls 0 2 200"
                      (curl "-sk --http2 -w ' %{http_version} %{http_code}'" (format nil "~a/tls" url))))
           (if (not (mac-swift-p))
               (skip "URLSession" "a Mac with swiftc only")
               (multiple-value-bind (output error status)
                   (uiop:run-program (list (uiop:native-namestring (interop-client)) url)
                                     :output :string :error-output :string :ignore-error-status t)
                 (declare (ignore error))
                 (check "RFC 9113 §3.2: URLSession (the Mac's own HTTP/2) over TLS 1.3: a GET, a 300,000-octet POST, the 100,000-octet response and ten GETs at once, each 200 over h2"
                        (list 0 13 t (list "GET /hello 200 h2 GET /hello 0" "POST /up 200 h2 POST /up 300000" "GET /big 200 h2 100000"))
                        (let ((lines (cl-ppcre:split "\\n" (string-trim '(#\Newline) output))))
                          (list status (length lines)
                                (every (lambda (l) (search " 200 h2 " l)) lines)
                                (subseq lines 0 (min 3 (length lines)))))))))
      (stop-http2-server server))))

(defun run-h4 ()
  "H4: TLS 1.3 over TCP. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-record-keys #'check-records #'check-client-hello #'check-tls-refusals
                      #'check-tls-interop))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&H4: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))

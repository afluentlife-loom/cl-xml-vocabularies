;;;; http2/test/h5.lisp — H5: the client's side: APNs' token (ES256 as RFC
;;;; 7515 Appendix A.3 works it, read from its semantic form), the TLS 1.3
;;;; client against this side's own server and against OpenSSL's (RSA and
;;;; P-384 certificates), each certificate refusal its alert, and the HTTP/2
;;;; client over it, against this side's server and against APNs itself.

(in-package #:cl-selvedge-http2-test)

(defun jws-section (number)
  "RFC 7515 Appendix NUMBER's text, its white space made single spaces."
  (cl-ppcre:regex-replace-all "\\s+" (semantic-value 7515 (format nil "string(//section[@number = '~a']/text)" number)) " "))

(defun octet-array (text)
  "The octets a JSON array of numbers in TEXT, [123, 34, ...], spells."
  (map 'octets #'parse-integer (cl-ppcre:all-matches-as-strings "\\d+" text)))

(defun check-jws ()
  (let* ((a1 (jws-section "a.1.1"))
         (a3 (jws-section "a.3.1"))
         (arrays (cl-ppcre:all-matches-as-strings "\\[\\d+(?:, \\d+)*\\]" a3))
         (header (octet-array (first arrays)))
         (signing-input (octet-array (second arrays)))
         (payload (octet-array (cl-ppcre:register-groups-bind (array) ("is the JWS Payload: (\\[[\\d, ]+\\])" a1) array)))
         (compact (cl-ppcre:register-groups-bind (parts) ("Compact Serialization \\(with line breaks for display purposes only\\): ([A-Za-z0-9_. -]+?) (?:[A-Z][a-z])" a3)
                    (remove #\Space parts)))
         ;; the header and payload from the compact serialization; the
         ;; signature from its own sentence, which ends where "Concatenating"
         ;; begins (it starts "Dt", which reads like a sentence's start)
         (segments (list (first (uiop:split-string compact :separator "."))
                         (second (uiop:split-string compact :separator "."))
                         (cl-ppcre:register-groups-bind (v) ("produces this value \\(with line breaks for display purposes only\\): (.+?) Concatenating" a3)
                           (remove #\Space v))))
         (jwk (lambda (name) (base64url-decode (cl-ppcre:register-groups-bind (v) ((format nil "\"~a\":\"([^\"]+)\"" name) a3) v))))
         (r (octet-array (cl-ppcre:register-groups-bind (v) ("\\| R \\|([^SA-Za-z]+)\\| S" a3) v)))
         (s (octet-array (cl-ppcre:register-groups-bind (v) ("\\| S \\|([\\d,| \\]\\[]+)\\+" a3) v)))
         (point (octets 4 (funcall jwk "x") (funcall jwk "y"))))
    (check "RFC 7515 §2, Appendix A.3: Base64url as the RFC encodes: its header's octets, its payload's (A.1), and its signature R || S, each the segment of its compact serialization"
           (list (first segments) (second segments) (third segments) 32 32)
           (list (base64url-encode header) (base64url-encode payload) (base64url-encode (octets r s)) (length r) (length s)))
    (check "RFC 7515 Appendix A.3, RFC 7518 §3.4: the signing input is header . payload, encoded; the RFC's ES256 signature verifies under its JWK's key; one made here with its d verifies; the signature with an octet changed does not"
           (list t t t nil)
           (let ((input (selvedge-http2::string-octets (format nil "~a.~a" (first segments) (second segments))))
                 (d (funcall jwk "d")))
             (list (equalp input signing-input)
                   (selvedge-http2::es256-verify point input (octets r s))
                   (selvedge-http2::es256-verify point input (selvedge-http2::es256-sign d input))
                   (selvedge-http2::es256-verify point input (let ((bad (octets r s))) (setf (aref bad 5) (logxor 1 (aref bad 5))) bad)))))))

(defun shuttle (client server &optional (rounds 8))
  "Records between two sessions in process, both ways, ROUNDS times."
  (loop repeat rounds
        do (tls-receive server (tls-take-output client))
           (tls-receive client (tls-take-output server))))

(defun check-tls-client ()
  (let* ((credentials (test-certificate))
         (anchor (selvedge-quic::parse-certificate (car credentials))))
    (let ((server (selvedge-http2::make-tls-server (car credentials) (cdr credentials)))
          (client (make-tls-client "localhost" :anchors (list anchor))))
      (shuttle client server)
      (selvedge-http2::tls-send client (selvedge-http2::string-octets "ping"))
      (let ((at-server (tls-receive server (tls-take-output client))))
        (selvedge-http2::tls-send server (selvedge-http2::string-octets "pong"))
        (check "RFC 8446 §2: the client's handshake with this side's server, the server's certificate trusted for localhost, ALPN h2 agreed, application data both ways"
               (list :connected :connected "h2" "ping" "pong")
               (list (tls-session-state client) (tls-session-state server) (tls-session-protocol client)
                     (selvedge-http2::octets-string at-server)
                     (selvedge-http2::octets-string (tls-receive client (tls-take-output server)))))))
    (flet ((refusal (host anchors)
             (let ((server (selvedge-http2::make-tls-server (car credentials) (cdr credentials)))
                   (client (make-tls-client host :anchors anchors)))
               (shuttle client server)
               (list (tls-session-state client)
                     (let ((note (first (tls-session-log client)))) (and note (subseq note 4 (position #\: note))))))))
      (check "RFC 9525 §6, RFC 5280 §6.1: the client refuses this side's server for another name (bad_certificate) and when its certificate is no anchor of the client's (unknown_ca), each with its alert"
             (list (list :closed "bad_certificate") (list :closed "unknown_ca"))
             (list (refusal "other.example" (list anchor))
                   (refusal "localhost" (list (selvedge-quic::parse-certificate (car (test-certificate))))))))))

(defun tls-handshake-over-tcp (host port anchors)
  "A client's TLS handshake with HOST on PORT over TCP: the session once
connected or closed, or after ten seconds."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
        (session (make-tls-client host :anchors anchors))
        (buffer (selvedge-quic::make-octets 65536)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-connect socket #(127 0 0 1) port)
           (selvedge-http2::send-all socket (tls-take-output session))
           (handler-case
               (sb-ext:with-timeout 10
                 (loop until (member (tls-session-state session) '(:connected :closed))
                       do (multiple-value-bind (data length) (sb-bsd-sockets:socket-receive socket buffer nil)
                            (declare (ignore data))
                            (when (or (null length) (zerop length)) (return))
                            (tls-receive session (subseq buffer 0 length))
                            (selvedge-http2::send-all socket (tls-take-output session)))))
             (sb-ext:timeout () nil))
           session)
      (ignore-errors (sb-bsd-sockets:socket-close socket)))))

(defun check-tls-client-against-openssl ()
  "OpenSSL's s_server with a certificate made by OpenSSL, RSA 2048 (its
CertificateVerify RSASSA-PSS) and then EC on P-384 (ECDSA with SHA-384):
the client connects to each, trusting that certificate, ALPN h2."
  (let ((openssl (openssl-3)))
    (if (not openssl)
        (skip "OpenSSL's server, RSA 2048 and P-384" "no OpenSSL 3")
        (let ((results '()))
          (loop for (label key-options port) in '(("RSA 2048" ("rsa:2048") 8471)
                                                  ("P-384" ("ec" "-pkeyopt" "ec_paramgen_curve:P-384") 8472))
                do (uiop:with-temporary-file (:pathname base :keep t)
                     (let* ((dir (uiop:native-namestring base))
                            (key (format nil "~a.key" dir)) (cert (format nil "~a.crt" dir)))
                       (uiop:run-program (append (list openssl "req" "-x509" "-newkey") key-options
                                                 (list "-nodes" "-keyout" key "-out" cert "-days" "2"
                                                       "-subj" "/CN=localhost" "-addext" "subjectAltName=DNS:localhost"))
                                         :output nil :error-output nil :ignore-error-status t)
                       (let ((process (uiop:launch-program (list openssl "s_server" "-accept" (princ-to-string port) "-tls1_3"
                                                                 "-alpn" "h2" "-key" key "-cert" cert "-naccept" "1" "-quiet")
                                                           :output nil :error-output nil)))
                         (unwind-protect
                              (progn
                                (sleep 0.5)
                                (let ((session (tls-handshake-over-tcp "localhost" port
                                                                       (selvedge-quic::load-trust-anchors cert))))
                                  (push (list label (tls-session-state session) (tls-session-protocol session)) results)))
                           (ignore-errors (uiop:terminate-process process))
                           (ignore-errors (uiop:wait-process process))
                           (ignore-errors (delete-file key))
                           (ignore-errors (delete-file cert)))))))
          (check "RFC 8446 §4.4.3: the client against OpenSSL's server, an RSA 2048 certificate (RSASSA-PSS signing the handshake) and a P-384 one (ECDSA with SHA-384): connected to each, ALPN h2"
                 (list (list "RSA 2048" :connected "h2") (list "P-384" :connected "h2"))
                 (nreverse results))))))

(defun check-http2-client ()
  "The HTTP/2 client against this side's server: in process, then over TLS
and TCP."
  (let* ((server (make-server-connection 'echo-handler))
         (client (make-http2-client)))
    (flet ((pump () (loop repeat 20
                          do (http2-receive server (client-take-output client))
                             (http2-client-receive client (take-output server)))))
      (let* ((get (http2-request client "GET" "/hello" "test"))
             (post (http2-request client "POST" "/up" "test" :body (make-array 200000 :element-type '(unsigned-byte 8) :initial-element 2)))
             (big (http2-request client "GET" "/big" "test"))
             (many (loop for i below 10 collect (http2-request client "GET" (format nil "/many/~d" i) "test"))))
        (pump)
        (check "RFC 9113 §5.1.1, RFC 9113 §6.9: the client in process: a GET, a 200,000-octet POST (past both windows, given back as the server reads), the 100,000-octet response (past the client's windows) and ten more at once, streams 1, 3, 5 ... each answered, done"
               (list (list 200 "GET /hello 0") (list 200 "POST /up 200000") (list 200 100000) 10 '(1 3 5))
               (flet ((answer (id) (multiple-value-bind (status fields body) (http2-response client id)
                                     (declare (ignore fields))
                                     (list status (selvedge-http2::octets-string body)))))
                 (list (answer get) (answer post)
                       (list (nth-value 0 (http2-response client big)) (length (nth-value 2 (http2-response client big))))
                       (count-if (lambda (id) (and (eql 200 (http2-response client id)) (nth-value 3 (http2-response client id)))) many)
                       (list get post big)))))))
  (let* ((credentials (test-certificate))
         (server (start-http2-server 'echo-handler :tls credentials)))
    (unwind-protect
         (let ((link (open-http2-link "localhost" :port (http2-server-port server)
                                      :anchors (list (selvedge-quic::parse-certificate (car credentials))))))
           (unwind-protect
                (check "RFC 9113 §3.2: the client over TLS and TCP, its connection kept: a GET, a POST and the large response in turn"
                       (list (list 200 "GET /tls 0") (list 200 "POST /tls 5") (list 200 100000))
                       (list (multiple-value-bind (s f b) (http2-link-fetch link "GET" "/tls") (declare (ignore f)) (list s (selvedge-http2::octets-string b)))
                             (multiple-value-bind (s f b) (http2-link-fetch link "POST" "/tls" :body "hello") (declare (ignore f)) (list s (selvedge-http2::octets-string b)))
                             (multiple-value-bind (s f b) (http2-link-fetch link "GET" "/big") (declare (ignore f)) (list s (length b)))))
             (close-http2-link link)))
      (stop-http2-server server))))

(defun check-http2-client-messages ()
  "The client sends selvedge-http requests and returns selvedge-http
responses (plan-0005 S1): in process, then through HTTP:FETCH over TLS."
  (let* ((server (make-server-connection 'echo-handler))
         (client (make-http2-client)))
    (flet ((pump () (loop repeat 10
                          do (http2-receive server (client-take-output client))
                             (http2-client-receive client (take-output server))))
           (seen (id) (multiple-value-bind (response done error) (http2-message client id)
                        (list (http:response-status response) (http:content-text (http:response-content response))
                              (http:response-trailers response) done error))))
      (let ((up (http2-send client (http:make-request :method "POST" :scheme "http" :authority "test" :path "/up"
                                                      :content "abc" :trailers '(("x-sum" . "6")))))
            (trailers (http2-send client (http:make-request :scheme "http" :authority "test" :path "/trailers"))))
        (pump)
        (check "RFC 9113 §8.1: a request's trailers sent after its content, ending the stream; a response's trailers returned with it"
               '((200 "POST /up 3" nil t nil) (200 "body" (("x-checksum" . "42")) t nil))
               (list (seen up) (seen trailers))))))
  (let* ((credentials (test-certificate))
         (server (start-http2-server 'echo-handler :tls credentials)))
    (unwind-protect
         (let ((link (open-http2-link "localhost" :port (http2-server-port server)
                                      :anchors (list (selvedge-quic::parse-certificate (car credentials))))))
           (unwind-protect
                (check "RFC 9110 §15.6.1: HTTP:FETCH on a link, the authority the link's host: a GET answered, a handler's failure a 500"
                       '((200 "localhost|NIL") (500 "The server failed."))
                       (loop for path in '("/request" "/fail")
                             collect (let ((response (http:fetch link (http:make-request :path path))))
                                       (list (http:response-status response)
                                             (http:content-text (http:response-content response))))))
             (close-http2-link link)))
      (stop-http2-server server))))

(defun check-goaway-mid-flight ()
  "A server's graceful GOAWAY while two responses are in flight (plan-0005
H5): the streams at or below its Last-Stream-ID are still answered whole,
the one above it fails, and no new request is sent (RFC 9113 §6.8)."
  (let* ((server (make-server-connection 'echo-handler))
         (client (make-http2-client))
         (held '()))
    (labels ((without (octets ids)
               ;; OCTETS less every frame on a stream in IDS (none held: the
               ;; preface, which is not a frame, goes as it is)
               (if (null ids)
                   octets
                   (let ((kept (octets)) (start 0))
                     (loop (multiple-value-bind (frame next) (selvedge-http2::decode-http2-frame (subseq octets start))
                             (unless frame (return kept))
                             (unless (member (getf (cddr frame) :stream-identifier) ids)
                               (setf kept (octets kept (subseq octets start (+ start next)))))
                             (incf start next))))))
             (pump (n) (loop repeat n
                             do (http2-receive server (without (client-take-output client) held))
                                (http2-client-receive client (take-output server))))
             (seen (id) (multiple-value-bind (response done error) (http2-message client id)
                          (list done error (and response (length (http:response-content response)))))))
      (let ((one (http2-send client (http:make-request :scheme "http" :authority "test" :path "/big")))
            (three (http2-send client (http:make-request :scheme "http" :authority "test" :path "/big"))))
        (pump 1)
        (let ((five (http2-send client (http:make-request :scheme "http" :authority "test" :path "/after"))))
          (push five held)
          (let ((before (list (seen one) (seen three))))
            (selvedge-http2::emit server :goaway :last-stream-id three :error-code 0 :additional-debug-data (octets))
            (pump 12)
            (check "RFC 9113 §6.8: after a graceful GOAWAY, the streams at or below its Last-Stream-ID still answered whole, the one above it failed, no new request sent"
                   '(:in-flight ((t nil 100000) (t nil 100000) (t "NO_ERROR" nil)) :refused)
                   (list (if (some #'first before) before :in-flight)
                         (list (seen one) (seen three) (seen five))
                         (handler-case (progn (http2-send client (http:make-request :scheme "http" :authority "test" :path "/late"))
                                              :sent)
                           (error () :refused))))))))))

(defun concurrent-work (clink w)
  "Worker W's four requests on CLINK, in turn: a large response, a large
request body, two small ones; each answer's status and content (its length
for the large one)."
  (loop for r below 4
        collect (let* ((request (case r
                                  (0 (http:make-request :path "/big"))
                                  (1 (http:make-request :method "POST" :path "/up"
                                                        :content (make-array 200000 :element-type '(unsigned-byte 8)
                                                                                    :initial-element w)))
                                  (t (http:make-request :path (format nil "/w~d/~d" w r)))))
                       (response (http:fetch clink request)))
                  (list (http:response-status response)
                        (if (= r 0)
                            (length (http:response-content response))
                            (http:content-text (http:response-content response)))))))

(defun check-concurrent-link ()
  "Eight threads, four requests each, on one concurrent link over TLS:
large responses and a large request body among them; every answer right,
and more than one stream in flight at once (RFC 9113 §5)."
  (let* ((credentials (test-certificate))
         (server (start-http2-server 'echo-handler :tls credentials))
         (peak 0)
         (finished nil))
    (unwind-protect
         (let* ((clink (open-http2-concurrent-link "localhost" :port (http2-server-port server)
                                                   :anchors (list (selvedge-quic::parse-certificate (car credentials)))))
                (link (selvedge-http2::http2-concurrent-link-link clink)))
           (flet ((in-flight ()
                    (sb-thread:with-mutex ((selvedge-http2::http2-link-lock link))
                      (loop for s being the hash-values of (selvedge-http2::http2-client-streams (selvedge-http2::http2-link-client link))
                            count (not (selvedge-http2::client-stream-done s))))))
             (unwind-protect
                  (let* ((sampler (sb-thread:make-thread
                                   (lambda () (loop until finished do (setf peak (max peak (in-flight))) (sleep 0.001)))))
                         (workers (loop for w below 8
                                        collect (sb-thread:make-thread #'concurrent-work :arguments (list clink w))))
                         (results (mapcar #'sb-thread:join-thread workers)))
                    (setf finished t)
                    (sb-thread:join-thread sampler)
                    (check "RFC 9113 §5: 32 requests from eight threads on one concurrent link, every answer right, more than one stream in flight at once"
                           (list (loop for w below 8
                                       collect (list '(200 100000) '(200 "POST /up 200000")
                                                     (list 200 (format nil "GET /w~d/2 0" w))
                                                     (list 200 (format nil "GET /w~d/3 0" w))))
                                 t)
                           (list results (> peak 1))))
               (setf finished t)
               (close-http2-concurrent-link clink))))
      (stop-http2-server server))))

(defun check-apns ()
  "APNs itself, over the client's TLS and HTTP/2, its chain validated by
this side's own code: a push without a token refused MissingProviderToken,
one with a token of a key APNs does not know InvalidProviderToken. Real
pushes need the team's .p8 key, its ID and a device's token. It reaches
api.push.apple.com, so it runs only when LIVE-NETWORK-P."
  (let ((link (if (not (live-network-p))
                  (skip "APNs" "reaches the Internet: CXV_NET_LIVE unset")
                  (handler-case (open-http2-link "api.push.apple.com")
                    (error (e) (skip "APNs" (princ-to-string e)))))))
    (when (eq link :skip) (setf link nil))
    (when link
      (unwind-protect
           (let ((device (make-string 64 :initial-element #\0))
                 (topic "afluentlife.com.Selvedge-Studio-iPad")
                 (payload "{\"aps\":{\"alert\":\"H5\"}}"))
             (check "APNs over this side's TLS and HTTP/2 clients, Apple's chain trusted by its own validator: no token 403 MissingProviderToken; a JWT (RFC 7519) signed ES256 by a key APNs does not know 403 InvalidProviderToken; each with an apns-id; the token reused, not remade, within its lifetime"
                    (list (list 403 "MissingProviderToken" t) (list 403 "InvalidProviderToken" t) t)
                    (let ((provider (make-apns-provider "3Q73JHM4ZF" "ABCDE12345" (selvedge-quic::random-octets 32))))
                      (list (multiple-value-bind (status fields body)
                                (http2-link-fetch link "POST" (format nil "/3/device/~a" device)
                                                  :fields (list (cons "apns-topic" topic)) :body payload)
                              (list status (apns-reason body) (and (assoc "apns-id" fields :test #'string=) t)))
                            (multiple-value-bind (status reason id) (apns-push link provider device payload :topic topic)
                              (list status reason (and id t)))
                            (eq (provider-token provider) (provider-token provider :now (+ (get-universal-time) 600)))))))
        (close-http2-link link)))))

(defun run-h5 ()
  "H5: the client's side. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-jws #'check-tls-client #'check-tls-client-against-openssl #'check-http2-client #'check-http2-client-messages #'check-goaway-mid-flight #'check-concurrent-link #'check-apns))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&H5: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))

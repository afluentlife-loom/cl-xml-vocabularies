;;;; quic/test/q8.lisp — Q8: the client (client.lisp) against the server,
;;;; over loopback, and what an application protocol over QUIC needs of
;;;; both (plan-0006 S2): the ALPN each endpoint speaks (RFC 9001 §8.1),
;;;; streams either side opens (RFC 9000 §2.1), a stream reset
;;;; (RFC 9000 §19.4), an application's close (RFC 9000 §10.2.3), the
;;;; server's transport parameters checked (RFC 9000 §7.3) and its
;;;; certificate verified for a name (RFC 9525 §6).

(in-package #:cl-selvedge-quic-test)

(defparameter *q8-port* 4450)

(defun wait-for (predicate &optional (seconds 5))
  "PREDICATE's first true value within SECONDS, else NIL."
  (loop with until = (+ (get-internal-real-time) (* seconds internal-time-units-per-second))
        for value = (funcall predicate)
        when value return value
        when (> (get-internal-real-time) until) return nil
        do (sleep 0.005)))

(defun q8-server-handler (connection stream-id octets finished)
  "The server's side of Q8: a stream whose data is UNI is answered on a
unidirectional stream of the server's own; RESET, by resetting it with
0x10c; CLOSE, by closing the connection with the application's 0x101; any
other data is echoed."
  (let ((text (ignore-errors (sb-ext:octets-to-string octets :external-format :ascii))))
    (cond ((equal text "UNI")
           (let ((uni (open-local-stream connection :unidirectional t)))
             (connection-write connection uni (sb-ext:string-to-octets "from the server" :external-format :ascii) :fin t)))
          ((equal text "RESET") (connection-reset-stream connection stream-id #x10c))
          ((equal text "CLOSE") (error 'application-error :code #x101 :reason "bye"))
          (t (connection-write connection stream-id octets :fin finished)))))

(defstruct (q8-client (:conc-name q8-)) connection endpoint (received (make-hash-table)) (ended '()) (resets '()))

(defun q8-connect (&rest arguments &key (alpn '("selvedge")) (verify nil) &allow-other-keys)
  "A client of Q8's server on loopback, collecting what comes on each
stream, which streams ended, and which were reset."
  (let ((client (make-q8-client)))
    (multiple-value-bind (connection endpoint)
        (apply #'connect-endpoint #(127 0 0 1) *q8-port*
               :alpn alpn :verify verify
               :stream-handler (lambda (c id octets finished)
                                 (declare (ignore c))
                                 (setf (gethash id (q8-received client))
                                       (octets (gethash id (q8-received client) (octets)) octets))
                                 (when finished (push id (q8-ended client))))
               :reset-handler (lambda (c id code) (declare (ignore c)) (push (cons id code) (q8-resets client)))
               (loop for (key value) on arguments by #'cddr
                     unless (member key '(:alpn :verify)) append (list key value)))
      (setf (q8-connection client) connection (q8-endpoint client) endpoint))
    client))

(defun q8-send (client data &key (fin t))
  "DATA, a string or octets, on a new stream of CLIENT's own: its ID."
  (let ((id nil)
        (data (if (stringp data) (sb-ext:string-to-octets data :external-format :ascii) data)))
    (endpoint-send (q8-endpoint client) (q8-connection client)
                   (lambda ()
                     (setf id (open-local-stream (q8-connection client)))
                     (connection-write (q8-connection client) id data :fin fin)))
    id))

(defun server-connection (server)
  "The connection of SERVER's that is not closed, its last client's."
  (sb-thread:with-recursive-lock ((endpoint-lock server))
    (loop for c being the hash-values of (endpoint-connections server)
          unless (conn-closed c) return c)))

(defun check-client-offline ()
  "The client's first flight and its checks, driven directly."
  (let* ((client (make-client-connection :host "localhost" :verify nil :alpn '("h3")))
         (message (selvedge-quic::space-crypto-out (selvedge-quic::conn-initial client)))
         (hello (read-client-hello (subseq message 4)))
         (extensions (getf hello :extensions))
         (datagrams (selvedge-quic::outgoing-datagrams client)))
    (check "RFC 9000 §14.1: the client's first datagram, its Initial with the ClientHello, padded to 1200 octets"
           '(1 1200) (list (length datagrams) (length (first datagrams))))
    (check "RFC 9001 §8.4: the ClientHello's legacy_session_id is empty; RFC 6066 §3: server_name given for a name; RFC 9001 §8.1: ALPN offered; RFC 9001 §8.2: transport parameters, the client's own (RFC 9000 §7.3)"
           (list 0 t '("h3") (selvedge-quic::conn-scid client))
           (list (length (getf hello :legacy-session-id))
                 (and (extension extensions :server-name) t)
                 (selvedge-quic::alpn-protocols (extension extensions :application-layer-protocol-negotiation))
                 (getf (decode-transport-parameters (extension extensions :quic-transport-parameters) :from :client)
                       :initial-source-connection-id))))
  (let* ((client (make-client-connection :host "127.0.0.1" :verify nil))
         (message (selvedge-quic::space-crypto-out (selvedge-quic::conn-initial client))))
    (check "RFC 6066 §3: no server_name for an IP address"
           nil (and (extension (getf (read-client-hello (subseq message 4)) :extensions) :server-name) t)))
  (let ((client (make-client-connection :host "localhost" :verify nil)))
    (check "RFC 9000 §19.8: on a client, a stream the client initiates and has not opened is STREAM_STATE_ERROR, one the server initiates is opened"
           (list (transport-error-code "STREAM_STATE_ERROR") 1)
           (list (handler-case (progn (selvedge-quic::peer-stream client 4) nil) (quic-error (e) (quic-error-code e)))
                 (selvedge-quic::stream-id (selvedge-quic::peer-stream client 1))))
    (check "RFC 9000 §7.3: the server's original_destination_connection_id not the ID the client first sent to is TRANSPORT_PARAMETER_ERROR"
           (transport-error-code "TRANSPORT_PARAMETER_ERROR")
           (handler-case (progn (selvedge-quic::take-server-parameters
                                 client (encode-transport-parameters
                                         (list :original-destination-connection-id (random-octets 8)
                                               :initial-source-connection-id (selvedge-quic::conn-client-scid client))))
                                nil)
             (quic-error (e) (quic-error-code e)))))
  (let* ((client (make-client-connection :host "localhost" :verify nil))
         (close (selvedge-quic::close-with-error client (make-condition 'application-error :code #x101 :reason "secret")))
         (server (make-connection)))
    (receive-datagram server close)
    (check "RFC 9000 §10.2.3: an application's close in an Initial packet is a CONNECTION_CLOSE of type 0x1c, APPLICATION_ERROR, with no reason"
           (list :code #x0c :frame-type 0 :application nil :reason "")
           (conn-close-reason server))))

(defun check-loopback ()
  "The client against the server on loopback."
  (let ((server (start-endpoint :port *q8-port* :stream-handler 'q8-server-handler :alpn '("h3" "selvedge")))
        (clients '()))
    (flet ((connect (&rest arguments)
             (let ((client (apply #'q8-connect arguments)))
               (push client clients)
               client)))
      (unwind-protect
           (let* ((client (connect :alpn '("x" "selvedge" "h3")))
                  (connection (q8-connection client))
                  (done (wait-for (lambda () (eq (conn-state connection) :done))))
                  (peer (server-connection server)))
             (check "RFC 9001 §4.1.1: the client's handshake completes; RFC 9001 §4.1.2: HANDSHAKE_DONE confirms it"
                    '(t t) (list (and (member (conn-state connection) '(:established :done)) t) (and done t)))
             (check "RFC 7301 §3.2: the server speaks the first of its own protocols the client offers, and both sides know it (RFC 9001 §8.1)"
                    '("h3" "h3") (list (conn-protocol connection) (and peer (conn-protocol peer))))
             (let* ((data (random-octets 100000))
                    (id (q8-send client data)))
               (wait-for (lambda () (member id (q8-ended client))) 10)
               (check "RFC 9000 §2.1: 100 000 octets on a stream the client opened (ID 0), echoed whole"
                      (list 0 t) (list id (equalp data (gethash id (q8-received client))))))
             (q8-send client "UNI")
             (wait-for (lambda () (member 3 (q8-ended client))))
             (check "RFC 9000 §2.1: a unidirectional stream the server opened (ID 3) reaches the client"
                    "from the server" (sb-ext:octets-to-string (gethash 3 (q8-received client) (octets)) :external-format :ascii))
             (let ((id (q8-send client "RESET" :fin nil)))
               (wait-for (lambda () (q8-resets client)))
               (check "RFC 9000 §19.4: the server's RESET_STREAM reaches the client with its application error code"
                      (list (cons id #x10c)) (q8-resets client)))
             (close-connection (q8-endpoint client) connection #x102 "done")
             (wait-for (lambda () (and peer (conn-close-reason peer))))
             (check "RFC 9000 §19.19: the client's application close, type 0x1d, reaches the server: its code and reason"
                    (list :code #x102 :frame-type nil :application t :reason "done") (and peer (conn-close-reason peer)))
             (let* ((client (connect :alpn '("selvedge")))
                    (connection (q8-connection client)))
               (check "RFC 7301 §3.2: a client offering only selvedge gets it"
                      "selvedge" (conn-protocol connection))
               (q8-send client "CLOSE")
               (wait-for (lambda () (conn-close-reason connection)))
               (check "RFC 9000 §10.2.3: an application error signalled in the server's handler closes the connection with type 0x1d, the client told its code"
                      (list :code #x101 :frame-type nil :application t :reason "bye") (conn-close-reason connection)))
             (let* ((client (connect :alpn '("nope")))
                    (connection (q8-connection client)))
               (wait-for (lambda () (conn-close-reason connection)))
               (check "RFC 9001 §8.1: a client offering none of the server's protocols is refused with no_application_protocol (0x178)"
                      '(t #x178) (list (conn-closed connection) (getf (conn-close-reason connection) :code))))
             (let ((anchor (selvedge-quic::parse-certificate (first (selvedge-quic::endpoint-certificate server)))))
               (let ((client (connect :verify t :anchors (list anchor) :host "localhost")))
                 (check "RFC 9525 §6: the server's certificate verified for localhost by its own anchor"
                        t (and (member (conn-state (q8-connection client)) '(:established :done)) t)))
               (let* ((client (connect :verify t :anchors (list anchor) :host "example.com"))
                      (connection (q8-connection client)))
                 (check "RFC 9525 §6: not for another name: the client closes with bad_certificate (0x12a), which the server is told"
                        '(t nil t)
                        (list (conn-closed connection) (and (member (conn-state connection) '(:established :done)) t)
                              (and (wait-for (lambda ()
                                               (sb-thread:with-recursive-lock ((endpoint-lock server))
                                                 (loop for c being the hash-values of (endpoint-connections server)
                                                       thereis (eql (getf (conn-close-reason c) :code) #x12a)))))
                                   t))))))
        (dolist (client clients) (ignore-errors (stop-endpoint (q8-endpoint client))))
        (stop-endpoint server)))))

(defun check-stop-endpoint ()
  "internal record of 2026-12-18 (internal record of 2026-12-17 F1): STOP-ENDPOINT lets go of its socket only once
its reading thread has left. Before, it closed the socket under a reader
blocked in recvfrom and waited 2 s for it in vain; the next socket made took
the same descriptor, and the stopped reader's recvfrom, restarted after a
GC's signal, read that socket's datagrams. A client endpoint (its handshake
never answered), stopped; a socket made after it, a GC, a datagram to the
new socket: it must reach the new socket, not the stopped reader."
  (multiple-value-bind (connection endpoint) (connect-endpoint #(127 0 0 1) 9 :alpn '("selvedge") :verify nil :timeout 0.05)
    (declare (ignore connection))
    (let* ((reader (selvedge-quic::endpoint-thread endpoint))
           (fd (sb-bsd-sockets:socket-file-descriptor (selvedge-quic::endpoint-socket endpoint)))
           (start (get-internal-real-time)))
      (stop-endpoint endpoint)
      (check "internal record of 2026-12-18: STOP-ENDPOINT returns with its reading thread gone, at once (not after a 2 s wait)"
             '(nil t)
             (list (sb-thread:thread-alive-p reader)
                   (< (- (get-internal-real-time) start) (* 1/2 internal-time-units-per-second))))
      (let* ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp))
             (sender (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp))
             (got nil))
        (unwind-protect
             (progn
               (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
               (let ((taker (sb-thread:make-thread
                             (lambda ()
                               (setf got (nth-value 1 (sb-bsd-sockets:socket-receive
                                                       socket (make-array 2048 :element-type '(unsigned-byte 8)) nil))))
                             :name "internal record of 2026-12-18 taker")))
                 (sb-ext:gc :full t)
                 (sleep 0.05)
                 (sb-bsd-sockets:socket-send sender (make-array 100 :element-type '(unsigned-byte 8) :initial-element 7) 100
                                             :address (list #(127 0 0 1) (nth-value 1 (sb-bsd-sockets:socket-name socket))))
                 (wait-for (lambda () got) 2)
                 ;; the new socket takes the stopped one's descriptor when
                 ;; nothing else took it first (the lowest free); if something
                 ;; did, this cell proves nothing that run, and says so
                 (check "internal record of 2026-12-18: a datagram for the socket made after a stopped endpoint (on its descriptor) reaches that socket, after a GC"
                        100 got)
                 (unless (eql fd (sb-bsd-sockets:socket-file-descriptor socket))
                   (format t "       (the new socket took descriptor ~d, not the stopped endpoint's ~d)~%"
                           (sb-bsd-sockets:socket-file-descriptor socket) fd))
                 (unless got
                   (ignore-errors (sb-bsd-sockets:socket-shutdown socket :direction :input))
                   (sb-thread:join-thread taker :default nil :timeout 1))))
          (ignore-errors (sb-bsd-sockets:socket-close sender))
          (ignore-errors (sb-bsd-sockets:socket-close socket)))))))

(defun check-stop-endpoint-timer ()
  "internal record of 2026-12-21: STOP-ENDPOINT ends its timer by the timer's own return, on
ENDPOINT-STOPPING, and joins it; it never TERMINATE-THREADs it. The timer
takes the endpoint's lock and sends probes (a SOCKET-SEND to an address:
malloc and free) every 5 ms; a termination landing inside libmalloc leaves
its lock to a dead thread, and the next free (the reader's, on every
datagram) aborts the process (internal record of 2026-12-21 H1, H3). A client endpoint whose
server never answers keeps its timer sending; stopped, the timer must have
returned, with no termination made."
  (multiple-value-bind (connection endpoint) (connect-endpoint #(127 0 0 1) 9 :alpn '("selvedge") :verify nil :timeout 0.05)
    (declare (ignore connection))
    (let* ((ticker (selvedge-quic::endpoint-ticker endpoint))
           (terminated (terminations-during (lambda () (stop-endpoint endpoint)))))
      (check "internal record of 2026-12-21: STOP-ENDPOINT's timer leaves by its own return, joined, never by TERMINATE-THREAD (terminations, alive, how it ended)"
             '(0 nil :returned)
             (list terminated
                   (sb-thread:thread-alive-p ticker)
                   (if (eq (sb-thread:join-thread ticker :default :unwound :timeout 1) :unwound) :unwound :returned))))))

(defun run-q8 ()
  "Q8. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-client-offline #'check-loopback #'check-stop-endpoint #'check-stop-endpoint-timer))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&Q8: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))

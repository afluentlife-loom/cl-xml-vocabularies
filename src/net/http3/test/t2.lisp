;;;; http3/test/t2.lisp — T2: HTTP/3 (RFC 9114). First its registries as the
;;;; source holds them against the RFCs' own tables, read from their semantic
;;;; forms: RFC 9114 §11.2.1 to §11.2.4, RFC 9204 §8.1 and §8.2, RFC 9218 §16.
;;;; Then frames, settings and field sections offline. Then a server and a
;;;; client on loopback: requests answered, content, trailers, cookies, a
;;;; failing handler, GOAWAY; and a raw QUIC client speaking HTTP/3 frame by
;;;; frame, for what our own client never sends: malformed requests, frames
;;;; out of order, a control stream without SETTINGS, a second control
;;;; stream, a critical stream closed, resets, unknown and grease types, and
;;;; PRIORITY_UPDATE deciding which response goes first.

(in-package #:cl-selvedge-http3-test)

(defun spec (rfc expression)
  "EXPRESSION, an XPath, over RFC's semantic form: its values, a list."
  (let ((value (xpath expression (semantic rfc))))
    (if (listp value) value (list value))))

(defun registry-name (keyword)
  "KEYWORD as a registry spells a name: :MAX-PUSH-ID as \"MAX_PUSH_ID\"."
  (substitute #\_ #\- (symbol-name keyword)))

(defun check-registries ()
  (flet ((rows (rfc number)
           ;; each row of section NUMBER's table, (NAME VALUE): the first two cells
           (loop for (name value) on (spec rfc (format nil "//section[@number = '~a']/table/row/cell[position() <= 2]/string()" number))
                 by #'cddr
                 collect (list name (parse-integer value :start 2 :radix 16))))
         (sorted (list) (sort (copy-list list) #'< :key #'second)))
    (let ((frames (rows 9114 "11.2.1")))
      (check "RFC 9114 §11.2.1: the frame types the source holds are Table 2's"
             (remove "Reserved" frames :key #'first :test #'string=)
             (loop for (name . code) in +h3-frame-types+
                   unless (member name '(:priority-update :priority-update-push))
                     collect (list (registry-name name) code)))
      (check "RFC 9114 §11.2.1: the types reserved for HTTP/2's frames are Table 2's"
             (mapcar #'second (remove "Reserved" frames :key #'first :test-not #'string=))
             +h3-reserved-frame-types+))
    (cl-ppcre:register-groups-bind (from to name)
        ("Value: 0x([0-9A-F]+)-0x([0-9A-F]+) Frame Type: (\\S+)"
         (first (spec 9218 "string(//section[@number = '16']/block[contains(., 'PRIORITY_UPDATE') and starts-with(., 'Value: ')])")))
      (check "RFC 9218 §16: PRIORITY_UPDATE's two frame types are its registration's"
             (list (list name (parse-integer from :radix 16)) (list name (parse-integer to :radix 16)))
             (list (list "PRIORITY_UPDATE" (cdr (assoc :priority-update +h3-frame-types+)))
                   (list "PRIORITY_UPDATE" (cdr (assoc :priority-update-push +h3-frame-types+))))))
    (let ((settings (rows 9114 "11.2.2")))
      (check "RFC 9114 §11.2.2 and RFC 9204 §8.1: the settings the source holds are Table 3's and QPACK's"
             (sorted (append (remove "Reserved" settings :key #'first :test #'string=) (rows 9204 "8.1")))
             (sorted (loop for (name . code) in +h3-settings+ collect (list (registry-name name) code))))
      (check "RFC 9114 §11.2.2: the reserved settings are Table 3's"
             (mapcar #'second (remove "Reserved" settings :key #'first :test-not #'string=))
             +h3-reserved-settings+))
    (check "RFC 9114 §11.2.3: the error codes the source holds are Table 4's"
           (rows 9114 "11.2.3")
           (loop for (name . code) in +h3-errors+ collect (list name code)))
    (check "RFC 9114 §11.2.4 and RFC 9204 §8.2: the stream types the source holds are Table 5's and QPACK's"
           (mapcar (lambda (row) (list (string-downcase (first row)) (second row)))
                   (append (rows 9114 "11.2.4") (rows 9204 "8.2")))
           (loop for (type . code) in +h3-stream-types+
                 collect (list (format nil "~(~a~) stream" (substitute #\Space #\- (symbol-name type))) code)))))

(defun h3-refusal (thunk)
  "The name of the H3-ERROR THUNK signals, with :STREAM when a stream error;
NIL if it signals none."
  (handler-case (progn (funcall thunk) nil)
    (h3-error (e) (if (h3-error-stream-id e) (list (h3-error-code e) :stream) (h3-error-code e)))))

(defun check-frames-offline ()
  (let ((frame (encode-h3-frame :goaway (q:encode-varint 8))))
    ;; RFC 9114 §7.1: Type (i), Length (i), Frame Payload
    (check "RFC 9114 §7.1: a GOAWAY of 8 is type 0x07, length 1, payload 08" "070108" (octets-hex frame))
    (check "RFC 9114 §7.1: a frame is read whole, and not before"
           (list (multiple-value-list (read-h3-frame frame 0)) (read-h3-frame (subseq frame 0 2) 0))
           (list (list 7 (octets 8) 3) nil)))
  (let ((settings (list (cons 1 4096) (cons 7 16) (cons #x21 0))))
    (check "RFC 9114 §7.2.4.1: SETTINGS round trip, a grease identifier among them"
           settings (decode-settings (encode-settings settings))))
  (check "RFC 9114 §7.2.4: a setting twice, a reserved setting (0x02), a payload cut short"
         (list "H3_SETTINGS_ERROR" "H3_SETTINGS_ERROR" "H3_FRAME_ERROR")
         (list (h3-refusal (lambda () (decode-settings (encode-settings '((6 . 100) (6 . 200))))))
               (h3-refusal (lambda () (decode-settings (encode-settings '((2 . 1))))))
               (h3-refusal (lambda () (decode-settings (octets #x06))))))
  (check "RFC 9114 §7.2.4.1: grease identifiers are 0x1f * N + 0x21"
         (list t t t nil nil)
         (mapcar #'h3::h3-grease-p (list #x21 #x40 (+ #x21 (* #x1f 1000)) #x22 6)))
  (check "RFC 9114 §7.1: a GOAWAY payload with more than its ID is H3_FRAME_ERROR"
         "H3_FRAME_ERROR" (h3-refusal (lambda () (h3::payload-integers (octets 8 0) 1 "GOAWAY"))))
  (check "RFC 9218 §7.2: a PRIORITY_UPDATE payload is the element ID, then the field value"
         (list 4 "u=1, i")
         (multiple-value-list (h3::decode-priority-update (octets (q:encode-varint 4) (map 'list #'char-code "u=1, i"))))))

(defun check-fields-offline ()
  (let ((good '((":method" . "GET") (":scheme" . "https") (":authority" . "example.com") (":path" . "/"))))
    (flet ((problem (fields &optional (kind :request)) (and (h3::field-section-problem fields kind) t)))
      (check "RFC 9114 §4.3.1: a request with its four pseudo-header fields is well formed" nil (problem good))
      (check "RFC 9114 §4.2, §4.3, §4.3.1: malformed requests (RFC 9114 §4.1.2)"
             '(t t t t t t t t)
             (list (problem (append good '(("Accept" . "*/*"))))              ; upper case
                   (problem (append '(("accept" . "*/*")) good))              ; pseudo after regular
                   (problem (append good '(("connection" . "close"))))        ; connection-specific
                   (problem (append good '(("te" . "gzip"))))                 ; TE other than trailers
                   (problem (remove ":path" good :key #'car :test #'string=)) ; no :path
                   (problem (append good '((":method" . "POST"))))            ; twice
                   (problem (append good '((":status" . "200"))))             ; a response's
                   (problem (remove ":authority" good :key #'car :test #'string=)))) ; https, no authority nor Host
      (check "RFC 9114 §4.2: TE: trailers is allowed" nil (problem (append good '(("te" . "trailers")))))
      (check "RFC 9114 §4.3.2: a response needs :status, and trailers carry no pseudo-header field"
             '(nil t t)
             (list (problem '((":status" . "200") ("content-type" . "text/plain")) :response)
                   (problem '(("content-type" . "text/plain")) :response)
                   (problem '((":status" . "200")) :trailers))))
    (check "RFC 9114 §4.2.1: cookies split in fields are joined with \"; \""
           "a=1; b=2"
           (http:field-value (http:request-fields (h3::request-from-fields (append good '(("cookie" . "a=1") ("cookie" . "b=2"))) nil nil))
                             "cookie"))
    (check "RFC 9114 §4.2.2: a field section's size is each name and value with 32"
           (+ 32 7 3 32 5 1) (h3::field-section-size '((":method" . "GET") (":path" . "/"))))
    (check "RFC 9114 §4.2: names go lower case, and connection-specific fields are not sent"
           '(("accept" . "*/*"))
           (h3::outgoing-fields '(("Accept" . "*/*") ("Connection" . "keep-alive") ("Keep-Alive" . "5")
                                  ("Transfer-Encoding" . "chunked") ("Upgrade" . "h2c") ("Proxy-Connection" . "x"))))))

(defparameter *t2-port* 4460)

(defun big-content (length)
  "LENGTH octets that are not all alike."
  (let ((content (make-array length :element-type '(unsigned-byte 8))))
    (dotimes (i length content)
      (setf (aref content i) (mod (* i 7) 251)))))

(defun t2-handler (request)
  "The loopback server's answers, by path: /hello, /echo (the content back,
what came in its fields and trailers told in the response's), /big
(200 000 octets), /size/N (N octets), /fail (the handler fails)."
  (let ((path (http:request-path request)))
    (cond ((string= path "/hello")
           (http:make-response :fields '(("content-type" . "text/plain")) :content "hello"))
          ((string= path "/echo")
           (http:make-response :fields (list (cons "x-method" (http:request-method request))
                                             (cons "x-cookie" (or (http:field-value (http:request-fields request) "cookie") ""))
                                             (cons "x-trailer" (or (http:field-value (http:request-trailers request) "x-check") "")))
                               :content (http:request-content request)
                               :trailers (list (cons "x-length" (format nil "~d" (length (http:request-content request)))))))
          ((string= path "/big")
           (http:make-response :content (big-content 200000)))
          ((and (> (length path) 6) (string= path "/size/" :end1 6))
           (http:make-response :content (big-content (parse-integer path :start 6))))
          ((string= path "/fail")
           (error "a handler that fails, on purpose"))
          (t (http:make-response :status 404)))))

(defstruct raw
  "A QUIC client speaking HTTP/3 by hand, frame by frame: what came on each
stream (DATA, by ID), each arrival in turn (EVENTS, newest first, each (ID
LENGTH FINISHED)), and the server's resets (RESETS, each (ID . CODE))."
  endpoint connection (data (make-hash-table)) (events '()) (resets '()))

(defun raw-connect ()
  "A raw client connected to the loopback server, ALPN \"h3\"."
  (let ((raw (make-raw)))
    (multiple-value-bind (connection endpoint)
        (q:connect-endpoint #(127 0 0 1) *t2-port* :host "localhost" :alpn '("h3") :verify nil
                            :stream-handler (lambda (connection id octets finished)
                                              (declare (ignore connection))
                                              (setf (gethash id (raw-data raw)) (octets (gethash id (raw-data raw) (octets)) octets))
                                              (push (list id (length octets) finished) (raw-events raw)))
                            :reset-handler (lambda (connection id code)
                                             (declare (ignore connection))
                                             (push (cons id code) (raw-resets raw))))
      (setf (raw-endpoint raw) endpoint (raw-connection raw) connection)
      raw)))

(defun raw-do (raw function)
  "FUNCTION run on RAW's connection under its endpoint's lock, what it
writes then sent."
  (q:endpoint-send (raw-endpoint raw) (raw-connection raw) (lambda () (funcall function (raw-connection raw)))))

(defun headers-frame (id fields)
  "A HEADERS frame of FIELDS for stream ID, QPACK with the static table
alone."
  (encode-h3-frame :headers (encode-field-section (make-qpack-encoder) id fields)))

(defun get-fields (path)
  "A GET of PATH from the loopback server, as a header section."
  (list (cons ":method" "GET") (cons ":scheme" "https") (cons ":authority" "localhost") (cons ":path" path)))

(defun raw-status (raw id)
  "The status of the response that came whole on RAW's stream ID within a
few seconds, read from its first frame; NIL if none did."
  (when (selvedge-quic-test::wait-for
         (lambda () (find-if (lambda (event) (and (= (first event) id) (third event))) (raw-events raw))))
    (multiple-value-bind (type payload) (read-h3-frame (gethash id (raw-data raw)) 0)
      (and (eql type 1)
           (cdr (assoc ":status" (decode-field-section (make-qpack-decoder) id payload) :test #'string=))))))

(defun raw-reset (raw id)
  "The name of the error the server reset RAW's stream ID with, within a
few seconds; NIL if it did not."
  (let ((code (selvedge-quic-test::wait-for (lambda () (cdr (assoc id (raw-resets raw)))))))
    (and code (h3::h3-code-name code))))

(defun raw-closed (raw)
  "The name of the error the server closed RAW's connection with, within a
few seconds; NIL if it did not."
  (let ((connection (raw-connection raw)))
    (and (selvedge-quic-test::wait-for (lambda () (q:conn-closed connection)))
         (let ((code (getf (q:conn-close-reason connection) :code)))
           (and code (h3::h3-code-name code))))))

(defun raw-closing (function)
  "FUNCTION called with a raw client, then the client let go of."
  (let ((raw (raw-connect)))
    (unwind-protect (funcall function raw)
      (q:stop-endpoint (raw-endpoint raw)))))

(defun check-client (client)
  "Our client against our server, on CLIENT's connection."
  (let ((hello (http:fetch client (http:make-request :path "/hello"))))
    (check "RFC 9114 §4.1: a GET answered: 200, its fields and content"
           (list 200 "text/plain" "hello")
           (list (http:response-status hello) (http:field-value (http:response-fields hello) "content-type")
                 (http:content-text (http:response-content hello)))))
  (let ((echo (http:fetch client (http:make-request :method "POST" :path "/echo" :content "posted content"
                                                    :fields '(("cookie" . "a=1") ("cookie" . "b=2"))
                                                    :trailers '(("x-check" . "yes"))))))
    (check "RFC 9114 §4.1, §4.2.1: a POST's content and trailers come through, its cookies joined; the response's trailers too"
           (list 200 "POST" "a=1; b=2" "yes" "posted content" '(("x-length" . "14")))
           (list (http:response-status echo)
                 (http:field-value (http:response-fields echo) "x-method")
                 (http:field-value (http:response-fields echo) "x-cookie")
                 (http:field-value (http:response-fields echo) "x-trailer")
                 (http:content-text (http:response-content echo))
                 (http:response-trailers echo))))
  (let ((big (http:fetch client (http:make-request :path "/big"))))
    (check "RFC 9114 §7.2.1: 200 000 octets of content, whole" t (equalp (big-content 200000) (http:response-content big))))
  (check "RFC 9110 §15.6.1: a handler that fails is answered with 500"
         500 (http:response-status (http:fetch client (http:make-request :path "/fail"))))
  (check "RFC 9110 §9.3.2: HEAD is answered without content"
         (list 200 0)
         (let ((head (http:fetch client (http:make-request :method "HEAD" :path "/hello"))))
           (list (http:response-status head) (length (http:response-content head)))))
  (let ((results (make-array 4 :initial-element nil)))
    (mapc #'sb-thread:join-thread
          (loop for i below 4
                collect (let ((i i))
                          (sb-thread:make-thread
                           (lambda ()
                             (setf (aref results i)
                                   (ignore-errors (length (http:response-content (http:fetch client (http:make-request :path "/big")))))))))))
    (check "RFC 9114 §4.1: four requests at once on one connection, each answered whole"
           '(200000 200000 200000 200000) (coerce results 'list)))
  (let* ((connection (http3-client-connection client))
         (settings (sb-thread:with-recursive-lock ((q:endpoint-lock (http3-client-endpoint client)))
                     (h3::session-peer-settings (q:conn-application-state connection)))))
    (check "RFC 9114 §7.2.4, RFC 9204 §5: the server's SETTINGS came: its QPACK table and blocked streams, and a grease setting"
           (list 4096 16 t)
           (list (h3::setting settings :qpack-max-table-capacity) (h3::setting settings :qpack-blocked-streams)
                 (and (find-if #'h3::h3-grease-p settings :key #'car) t)))))

(defun check-stream-errors ()
  "Stream errors (RFC 9114 §8): each ends one request stream, and the
connection goes on."
  (raw-closing
   (lambda (raw)
     (raw-do raw (lambda (c)
                   (q:connection-write c 0 (headers-frame 0 (append (get-fields "/hello") '(("X-Upper" . "no")))) :fin t)))
     (check "RFC 9114 §4.2, §4.1.2: a field name in upper case is malformed: the stream reset with H3_MESSAGE_ERROR"
            "H3_MESSAGE_ERROR" (raw-reset raw 0))
     (raw-do raw (lambda (c) (q:connection-write c 4 (octets) :fin t)))
     (check "RFC 9114 §4.1.2: a request stream ended with no request: H3_REQUEST_INCOMPLETE"
            "H3_REQUEST_INCOMPLETE" (raw-reset raw 4))
     (raw-do raw (lambda (c) (q:connection-write c 8 (headers-frame 8 (get-fields "/hello")))))
     (sleep 0.05)
     (raw-do raw (lambda (c) (q:connection-reset-stream c 8 (h3-code "H3_REQUEST_CANCELLED"))))
     (check "RFC 9114 §4.1.1: a request the client cancels, the server's side reset with H3_REQUEST_CANCELLED"
            "H3_REQUEST_CANCELLED" (raw-reset raw 8))
     (raw-do raw (lambda (c)
                   (q:connection-write c 12 (octets (encode-h3-frame #x21 (octets 1 2 3))
                                                    (headers-frame 12 (get-fields "/hello"))
                                                    (encode-h3-frame (+ #x21 (* #x1f 7)) (octets)))
                                       :fin t)
                   ;; a grease stream type, then junk
                   (q:connection-write c (q:open-local-stream c :unidirectional t)
                                       (octets (q:encode-varint (+ #x21 (* #x1f 3))) 9 9 9))))
     (check "RFC 9114 §9: grease frames on a request stream, a grease stream type: ignored, the request answered"
            "200" (raw-status raw 12))
     (check "RFC 9114 §8: after those stream errors the connection is still open" nil (q:conn-closed (raw-connection raw))))))

(defun connection-error-with (function)
  "The name of the error the server closes a raw connection with after
FUNCTION has written on it, (lambda (connection)); NIL if it does not."
  (raw-closing (lambda (raw) (raw-do raw function) (raw-closed raw))))

(defun check-connection-errors ()
  "Connection errors (RFC 9114 §8): each closes the connection with its code."
  (flet ((control (c &rest frames)
           ;; a control stream of the raw client's, FRAMES on it
           (let ((id (q:open-local-stream c :unidirectional t)))
             (q:connection-write c id (apply #'octets (q:encode-varint 0) frames))
             id))
         (settings () (encode-h3-frame :settings (encode-settings '((#x21 . 1))))))
    (check "RFC 9114 §4.1: DATA before HEADERS on a request stream: H3_FRAME_UNEXPECTED"
           "H3_FRAME_UNEXPECTED"
           (connection-error-with (lambda (c) (q:connection-write c 0 (encode-h3-frame :data (octets 1 2)) :fin t))))
    (check "RFC 9114 §7.2.8: a frame type reserved for HTTP/2's (0x02) on a request stream: H3_FRAME_UNEXPECTED"
           "H3_FRAME_UNEXPECTED"
           (connection-error-with (lambda (c) (q:connection-write c 0 (encode-h3-frame 2 (octets)) :fin t))))
    (check "RFC 9218 §7.2: PRIORITY_UPDATE on a request stream: H3_FRAME_UNEXPECTED"
           "H3_FRAME_UNEXPECTED"
           (connection-error-with (lambda (c) (q:connection-write c 0 (encode-h3-frame :priority-update (octets 0)) :fin t))))
    (check "RFC 9114 §6.2.1: a control stream that does not begin with SETTINGS: H3_MISSING_SETTINGS"
           "H3_MISSING_SETTINGS"
           (connection-error-with (lambda (c) (control c (encode-h3-frame :goaway (q:encode-varint 0))))))
    (check "RFC 9114 §7.2.4: a second SETTINGS: H3_FRAME_UNEXPECTED"
           "H3_FRAME_UNEXPECTED"
           (connection-error-with (lambda (c) (control c (settings) (settings)))))
    (check "RFC 9114 §6.2.1: a second control stream: H3_STREAM_CREATION_ERROR"
           "H3_STREAM_CREATION_ERROR"
           (connection-error-with (lambda (c) (control c (settings)) (control c (settings)))))
    (check "RFC 9114 §6.2.1: the control stream closed: H3_CLOSED_CRITICAL_STREAM"
           "H3_CLOSED_CRITICAL_STREAM"
           (connection-error-with (lambda (c) (q:connection-write c (control c (settings)) (octets) :fin t))))
    (check "RFC 9114 §6.2.2: a push stream from a client: H3_STREAM_CREATION_ERROR"
           "H3_STREAM_CREATION_ERROR"
           (connection-error-with (lambda (c) (q:connection-write c (q:open-local-stream c :unidirectional t) (octets 1 0)))))
    (check "RFC 9218 §7.2: a PRIORITY_UPDATE for a stream that is not a request stream: H3_ID_ERROR"
           "H3_ID_ERROR"
           (connection-error-with (lambda (c) (control c (settings) (encode-h3-frame :priority-update (octets 2 (char-code #\u)))))))
    (check "RFC 9114 §7.2.3: a CANCEL_PUSH for a push never promised: H3_ID_ERROR"
           "H3_ID_ERROR"
           (connection-error-with (lambda (c) (control c (settings) (encode-h3-frame :cancel-push (octets 0))))))
    (check "RFC 9114 §7.1: a frame cut short when its stream ends: H3_FRAME_ERROR"
           "H3_FRAME_ERROR"
           (connection-error-with (lambda (c) (q:connection-write c 0 (subseq (headers-frame 0 (get-fields "/hello")) 0 4) :fin t))))
    (check "RFC 9204 §2.2.3: a field section QPACK cannot decode: QPACK_DECOMPRESSION_FAILED"
           "QPACK_DECOMPRESSION_FAILED"
           ;; an encoded Required Insert Count of 382, past 2 * MaxEntries (256 for the server's
           ;; 4096 octets): RFC 9204 §4.5.1.1
           (connection-error-with (lambda (c) (q:connection-write c 0 (encode-h3-frame :headers (octets #xff #x7f 0)) :fin t))))))

(defun scheduled-order (server raw)
  "A recorder of the request streams SERVER's connection to RAW chooses to
send new data from (Q:CONN-SCHEDULER, RFC 9218 §10), installed now: a
function returning them in order, a stream listed again each time another
was chosen between. Data sent again after a loss does not pass through the
scheduler, and the order data ARRIVES in is the network's: loopback
reorders datagrams (internal record of 2026-12-18 F2), and a client delivers a stream's data
as soon as it is in order, so the arrival order alone can interleave two
responses the server sent one after the other."
  (let* ((endpoint (h3::http3-server-endpoint server))
         (port (nth-value 1 (sb-bsd-sockets:socket-name (q::endpoint-socket (raw-endpoint raw)))))
         (key (format nil "127.0.0.1:~d" port))
         (chosen '())
         (connection (selvedge-quic-test::wait-for
                      (lambda ()
                        (sb-thread:with-recursive-lock ((q:endpoint-lock endpoint))
                          (let ((connection (gethash key (q:endpoint-connections endpoint))))
                            (and connection (q::conn-scheduler connection) connection)))))))
    (when connection
      (sb-thread:with-recursive-lock ((q:endpoint-lock endpoint))
        (let ((inner (q::conn-scheduler connection)))
          (setf (q::conn-scheduler connection)
                (lambda (ids last)
                  ;; LAST is the stream a frame was last TAKEN from
                  ;; (CONN-LAST-SCHEDULED): a choice whose frame did not fit
                  ;; the packet is followed by another, and sent nothing
                  (when (and last (q:stream-bidirectional-p last) (not (eql last (first chosen))))
                    (push last chosen))
                  (funcall inner ids last))))))
    (lambda () (reverse chosen))))

(defun check-priority (server)
  "RFC 9218 on our server: two non-incremental responses at the default
urgency go one after the other; a PRIORITY_UPDATE that comes before its
request puts that request first. Judged by the order SERVER's connection
chooses to send the two in (SCHEDULED-ORDER), each response having come
whole to the client."
  (flet ((two-requests (raw &optional update)
           (let ((order (scheduled-order server raw)))
             (raw-do raw (lambda (c)
                           (when update
                             (let ((id (q:open-local-stream c :unidirectional t)))
                               (q:connection-write c id (octets (q:encode-varint 0)
                                                                (encode-h3-frame :settings (encode-settings '()))
                                                                (encode-h3-frame :priority-update
                                                                                 (octets (q:encode-varint 4) (map 'list #'char-code update)))))))))
             (sleep 0.1)
             (raw-do raw (lambda (c)
                           (q:connection-write c 0 (headers-frame 0 (get-fields "/size/60000")) :fin t)
                           (q:connection-write c 4 (headers-frame 4 (get-fields "/size/60000")) :fin t)))
             (let ((whole (and (selvedge-quic-test::wait-for
                                (lambda () (= 2 (count-if (lambda (event) (and (q:stream-bidirectional-p (first event)) (third event)))
                                                          (raw-events raw)))))
                               t)))
               ;; read once both have come: the order is the server's whole
               ;; sending of the two
               (list (funcall order) whole)))))
    (check "RFC 9218 §4, §10: two requests at the default urgency, not incremental: answered in turn, by stream ID"
           '((0 4) t) (raw-closing (lambda (raw) (two-requests raw))))
    (check "RFC 9218 §7.2, §10: a PRIORITY_UPDATE before its request (u=0): that request answered first"
           '((4 0) t) (raw-closing (lambda (raw) (two-requests raw "u=0"))))))

(defun check-goaway (server client)
  "RFC 9114 §5.2: after the server's GOAWAY, a request it has not seen is
rejected, at a raw client and at ours. Run last: the server takes no more."
  (raw-closing
   (lambda (raw)
     (raw-do raw (lambda (c) (q:connection-write c 0 (headers-frame 0 (get-fields "/hello")) :fin t)))
     (check "RFC 9114 §4.1: a raw request before the GOAWAY: answered" "200" (raw-status raw 0))
     (check "RFC 9114 §5.2: a GOAWAY sent on each connection" t (and (http3-server-goaway server) t))
     (raw-do raw (lambda (c) (q:connection-write c 4 (headers-frame 4 (get-fields "/hello")) :fin t)))
     (check "RFC 9114 §5.2: a request past the GOAWAY's ID: reset with H3_REQUEST_REJECTED"
            "H3_REQUEST_REJECTED" (raw-reset raw 4))))
  ;; check-client's nine requests took streams 0 to 32, so the first the
  ;; server has not seen is 36
  (check "RFC 9114 §5.2: our client is told the GOAWAY's ID, the first request stream the server did not see"
         36
         (selvedge-quic-test::wait-for
          (lambda ()
            (sb-thread:with-recursive-lock ((q:endpoint-lock (http3-client-endpoint client)))
              (h3::session-goaway-received (q:conn-application-state (http3-client-connection client)))))))
  (check "RFC 9114 §5.2: our client, after the server's GOAWAY, does not send: H3_REQUEST_REJECTED"
         "H3_REQUEST_REJECTED"
         (handler-case (progn (http:fetch client (http:make-request :path "/hello")) nil)
           (http:http-exchange-error (e) (http:http-exchange-error-code e)))))

(defun run-t2 ()
  "T2: HTTP/3. Return the number passed and the number failed. The live
cells on loopback ran under internal record of 2026-12-17's finding F1 (booked) until
internal record of 2026-12-18 found its cause: a raw client that took nothing from the server
after the handshake had had its datagrams taken by the reading threads of
raw clients stopped before it (STOP-ENDPOINT closed a socket under its
reader; the next socket took the descriptor). Repaired there; nothing here
is booked."
  (setf *results* '())
  (dolist (part (list #'check-registries #'check-frames-offline #'check-fields-offline))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((server (start-http3-server #'t2-handler :port *t2-port*))
        (client nil))
    (unwind-protect
         (progn
           (setf client (handler-case (http3-connect #(127 0 0 1) *t2-port* :host "localhost" :verify nil)
                          (error (e) (push nil *results*) (format t "~&  x  ~a~%" e) nil)))
           (dolist (part (list (lambda () (check-client client)) #'check-stream-errors #'check-connection-errors
                               (lambda () (check-priority server)) (lambda () (check-goaway server client))))
             (handler-case (funcall part)
               (error (e) (push nil *results*) (format t "~&  x  ~a~%" e)))))
      (when client (ignore-errors (http3-close client)))
      (stop-http3-server server :grace 0)))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&T2: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))

;;;; http2/test/h3.lisp — H3: a server's connection, driven frame by frame
;;;; through what RFC 9113 requires of it (settings, flow control, field
;;;; blocks across CONTINUATION, requests well formed, streams' states,
;;;; each error a stream's or the connection's as the RFC says), and
;;;; over TCP against curl, whose HTTP/2 is nghttp2's.

(in-package #:cl-selvedge-http2-test)

(defun pattern-octets (n)
  "N octets counting up modulo 251, so that a shifted or dropped run shows."
  (let ((octets (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n octets) (setf (aref octets i) (mod i 251)))))

(defun echo-handler (request)
  "Answers with the method, path and content's length; /big with 100,000
octets; /fields with a field long enough to need CONTINUATION frames;
/trailers with content and a trailer; /request with its authority and
cookie; /fail by failing; /bytes/N with N octets of PATTERN-OCTETS."
  (let ((path (http:request-path request)))
    (cond ((equal path "/big")
           (http:make-response :fields '(("content-type" . "application/octet-stream"))
                               :content (make-array 100000 :element-type '(unsigned-byte 8) :initial-element 7)))
          ((equal path "/fields")
           (http:make-response :fields (list (cons "x-long" (make-string 40000 :initial-element #\a))) :content "ok"))
          ((equal path "/trailers")
           (http:make-response :content "body" :trailers '(("x-checksum" . "42"))))
          ((equal path "/request")
           (http:make-response :content (format nil "~a|~a" (http:request-authority request)
                                                (http:field-value (http:request-fields request) "cookie"))))
          ((equal path "/fail")
           (error "The handler fails on purpose."))
          ((and (stringp path) (eql 0 (search "/bytes/" path)))
           (http:make-response :fields '(("content-type" . "application/octet-stream"))
                               :content (pattern-octets (parse-integer path :start 7))))
          (t (http:make-response :fields '(("content-type" . "text/plain"))
                                 :content (format nil "~a ~a ~d" (http:request-method request) path
                                                  (length (http:request-content request))))))))

(defstruct (peer (:constructor make-peer (connection)))
  "A client driving a server's CONNECTION: its HPACK encoder and decoder,
and what the server has sent, read as frames."
  connection
  (encoder (make-hpack-context))
  (decoder (make-hpack-context)))

(defun request-block (peer &rest fields)
  "FIELDS (alternating names and values) as a field block, :method GET,
:scheme http and :authority test first unless given."
  (let ((pairs (loop for (name value) on fields by #'cddr collect (cons name value))))
    (dolist (default '((":authority" . "test") (":scheme" . "http") (":method" . "GET")))
      (unless (assoc (car default) pairs :test #'string=) (push default pairs)))
    (hpack-encode (peer-encoder peer) pairs)))

(defun exchange (peer &rest frames)
  "FRAMES (octets, or lists for ENCODE-HTTP2-FRAME) sent to the server; what
it sent back, each frame summarised: (:headers ID FIELDS END-STREAM),
(:data ID OCTETS END-STREAM), (:rst-stream ID ERROR), (:goaway ERROR),
(:window-update ID INCREMENT), (:settings ACK), (:ping ACK); CONTINUATION
frames joined to their HEADERS."
  (let ((connection (peer-connection peer)))
    (http2-receive connection (apply #'octets (mapcar (lambda (f) (if (listp f) (apply #'encode-http2-frame f) f)) frames)))
    (let ((out (take-output connection)) (at 0) (summary '()) (block nil) (open nil))
      (loop
        (multiple-value-bind (frame next) (decode-http2-frame out :start at :max-frame-size 16777215)
          (unless frame (return))
          (setf at next)
          (let ((f (cddr frame)))
            (flet ((error-name (code) (car (rassoc code +http2-errors+)))
                   (flag (key) (eql (getf f key) 1)))
              (case (second frame)
                ((:headers :continuation)
                 (setf block (if (eq (second frame) :headers)
                                 (getf f :field-block-fragment)
                                 (octets block (getf f :field-block-fragment))))
                 (when (eq (second frame) :headers) (setf open (list (getf f :stream-identifier) (flag :end_stream-flag))))
                 (when (flag :end_headers-flag)
                   (push (list :headers (first open) (hpack-decode (peer-decoder peer) block) (second open)) summary)))
                (:data (push (list :data (getf f :stream-identifier) (getf f :data) (flag :end_stream-flag)) summary))
                (:rst-stream (push (list :rst-stream (getf f :stream-identifier) (error-name (getf f :error-code))) summary))
                (:goaway (push (list :goaway (error-name (getf f :error-code))) summary))
                (:window-update (push (list :window-update (getf f :stream-identifier) (getf f :window-size-increment)) summary))
                (:settings (push (list :settings (flag :ack-flag)) summary))
                (:ping (push (list :ping (flag :ack-flag)) summary)))))))
      (nreverse summary))))

(defun started (&key (settings nil settings-p) (client-settings '()))
  "A peer on a new server connection, past both prefaces: the server's
SETTINGS read, the client's preface and SETTINGS sent and acknowledged."
  (let ((peer (make-peer (if settings-p
                             (selvedge-http2::make-server-connection 'echo-handler :settings settings)
                             (selvedge-http2::make-server-connection 'echo-handler)))))
    (exchange peer +client-preface+ (list :settings :setting client-settings))
    peer))

(defun answer (summary id)
  "What SUMMARY says the server answered on stream ID: its :status and its
body as text, or its RST_STREAM error."
  (let ((reset (find-if (lambda (s) (and (eq (first s) :rst-stream) (eql (second s) id))) summary)))
    (if reset
        (third reset)
        (list (cdr (assoc ":status" (third (find-if (lambda (s) (and (eq (first s) :headers) (eql (second s) id))) summary))
                          :test #'string=))
              (map 'string #'code-char
                   (apply #'octets (loop for s in summary when (and (eq (first s) :data) (eql (second s) id)) collect (third s))))))))

(defun goaway (summary)
  (second (find :goaway summary :key #'first)))

(defun check-prefaces ()
  (let* ((connection (make-server-connection 'echo-handler))
         (first (decode-http2-frame (take-output connection)))
         (peer (make-peer connection))
         (opening (exchange peer +client-preface+ '(:settings :setting ((:identifier 4 :value 100000)))
                            '(:ping :opaque-data #(1 2 3 4 5 6 7 8)))))
    (check "RFC 9113 §3.4: the server's preface a SETTINGS frame, no push, 100 streams and no RFC 7540 priorities (RFC 9218 §2.1); the client's preface taken, its SETTINGS acknowledged (RFC 9113 §6.5.3), its PING answered (RFC 9113 §6.7)"
           (list :settings '((:identifier 3 :value 100) (:identifier 2 :value 0) (:identifier 9 :value 1)) '((:settings t) (:ping t)))
           (list (second first) (getf (cddr first) :setting) opening)))
  (check "RFC 9113 §3.4: a connection that does not begin with the client preface is a PROTOCOL_ERROR"
         "PROTOCOL_ERROR"
         (goaway (exchange (make-peer (make-server-connection 'echo-handler))
                           (map 'octets #'char-code (format nil "GET / HTTP/1.1~c~c~c~c" #\Return #\Newline #\Return #\Newline))))))

(defun check-requests ()
  (let ((peer (started)))
    (check "RFC 9113 §8.1: a GET answered on its stream, a POST's body taken across DATA frames, trailers ending a request (RFC 9113 §8.1), streams answered in turn"
           (list '("200" "GET /a 0") '("200" "POST /b 5") '("200" "POST /c 3"))
           (list (answer (exchange peer (list :headers :stream-identifier 1 :end_headers-flag 1 :end_stream-flag 1
                                              :field-block-fragment (request-block peer ":path" "/a")))
                         1)
                 (answer (exchange peer (list :headers :stream-identifier 3 :end_headers-flag 1
                                              :field-block-fragment (request-block peer ":method" "POST" ":path" "/b"))
                                   (list :data :stream-identifier 3 :data (octets 1 2))
                                   (list :data :stream-identifier 3 :data (octets 3 4 5) :end_stream-flag 1))
                         3)
                 (answer (exchange peer (list :headers :stream-identifier 5 :end_headers-flag 1
                                              :field-block-fragment (request-block peer ":method" "POST" ":path" "/c"))
                                   (list :data :stream-identifier 5 :data (octets 1 2 3))
                                   (list :headers :stream-identifier 5 :end_headers-flag 1 :end_stream-flag 1
                                         :field-block-fragment (hpack-encode (peer-encoder peer) '(("x-sum" . "6")))))
                         5))))
  (let* ((peer (started))
         (block (request-block peer ":path" "/split")))
    (check "RFC 9113 §4.3, RFC 9113 §6.10: a field block over HEADERS and two CONTINUATION frames decoded whole"
           '("200" "GET /split 0")
           (answer (exchange peer (list :headers :stream-identifier 1 :end_stream-flag 1 :field-block-fragment (subseq block 0 2))
                             (list :continuation :stream-identifier 1 :field-block-fragment (subseq block 2 4))
                             (list :continuation :stream-identifier 1 :end_headers-flag 1 :field-block-fragment (subseq block 4)))
                   1)))
  (let* ((peer (started))
         (summary (exchange peer (list :headers :stream-identifier 1 :end_headers-flag 1 :end_stream-flag 1
                                       :field-block-fragment (request-block peer ":path" "/fields")))))
    (check "RFC 9113 §4.3: a response's field block longer than the peer's SETTINGS_MAX_FRAME_SIZE sent over HEADERS and CONTINUATION, decoded whole"
           (list "200" 40000 "ok")
           (list (first (answer summary 1))
                 (length (cdr (assoc "x-long" (third (find :headers summary :key #'first)) :test #'string=)))
                 (second (answer summary 1))))))

(defun check-malformed ()
  (let ((peer (started)))
    (flet ((try (id &rest fields)
             (answer (exchange peer (list :headers :stream-identifier id :end_headers-flag 1 :end_stream-flag 1
                                          :field-block-fragment (apply #'request-block peer fields)))
                     id)))
      (check "RFC 9113 §8.1.1, RFC 9113 §8.2, RFC 9113 §8.3.1: malformed requests each a stream PROTOCOL_ERROR, the connection going on: a name in upper case, no :path, a connection-specific field, TE but trailers, a pseudo-header field after a regular one, an unknown pseudo-header field, :path twice; then a good one answered"
             (append (make-list 7 :initial-element "PROTOCOL_ERROR") (list '("200" "GET /fine 0")))
             (list (try 1 ":path" "/" "X-Upper" "1")
                   (try 3)
                   (try 5 ":path" "/" "connection" "keep-alive")
                   (try 7 ":path" "/" "te" "gzip")
                   (try 9 "accept" "*/*" ":path" "/")
                   (try 11 ":path" "/" ":nonsense" "1")
                   (try 13 ":path" "/" ":path" "/again")
                   (try 15 ":path" "/fine")))))
  (let ((peer (started)))
    (check "RFC 9113 §8.1.1: a body shorter than its content-length a stream PROTOCOL_ERROR"
           "PROTOCOL_ERROR"
           (answer (exchange peer (list :headers :stream-identifier 1 :end_headers-flag 1
                                        :field-block-fragment (request-block peer ":method" "POST" ":path" "/" "content-length" "10"))
                             (list :data :stream-identifier 1 :data (octets 1 2 3) :end_stream-flag 1))
                   1))))

(defun check-semantics ()
  "The handler answers selvedge-http requests with selvedge-http responses
(plan-0005 S1)."
  (let ((peer (started)))
    (flet ((ask (id &rest fields)
             (exchange peer (list :headers :stream-identifier id :end_headers-flag 1 :end_stream-flag 1
                                  :field-block-fragment (apply #'request-block peer fields)))))
      (let ((trailers (ask 1 ":path" "/trailers")))
        (check "RFC 9113 §8.1: a response's trailers a field block after its content, ending the stream"
               '((:headers nil nil) (:data "body" nil) (:headers (("x-checksum" . "42")) t))
               (loop for s in trailers
                     when (eql (second s) 1)
                       collect (case (first s)
                                 (:headers (list :headers (if (assoc ":status" (third s) :test #'string=) nil (third s))
                                                 (fourth s)))
                                 (:data (list :data (map 'string #'code-char (third s)) (fourth s)))))))
      (check "RFC 9110 §15.6.1: a handler that fails answered 500; RFC 9110 §9.3.2: HEAD answered without content, in one HEADERS frame"
             '(("500" "The server failed.") (("200" "") ((:headers t))))
             (list (answer (ask 3 ":path" "/fail") 3)
                   (let ((head (ask 5 ":method" "HEAD" ":path" "/a")))
                     (list (answer head 5) (loop for s in head when (eql (second s) 5) collect (list (first s) (fourth s)))))))
      (check "RFC 9113 §8.2.3: the cookie's crumbs joined into one field line; RFC 9113 §8.3.1: Host the authority when there is no :authority"
             '(("200" "test|a=1; b=2") ("200" "example.org|NIL"))
             (list (answer (ask 7 ":path" "/request" "cookie" "a=1" "cookie" "b=2") 7)
                   (answer (exchange peer (list :headers :stream-identifier 9 :end_headers-flag 1 :end_stream-flag 1
                                                :field-block-fragment
                                                (hpack-encode (peer-encoder peer)
                                                              '((":method" . "GET") (":scheme" . "http") (":path" . "/request")
                                                                ("host" . "example.org")))))
                           9)))
      (check "RFC 9113 §8.2.1, RFC 9110 §5.5: a field value with leading white space a malformed request, a stream PROTOCOL_ERROR"
             "PROTOCOL_ERROR"
             (answer (ask 11 ":path" "/" "accept" " */*") 11))
      (check "RFC 9113 §8.3.1, RFC 9110 §7.1: an empty :path a malformed request, a stream PROTOCOL_ERROR (h2spec http2/8.1.2.3/1)"
             "PROTOCOL_ERROR"
             (answer (ask 13 ":path" "") 13)))))

(defun check-connection-errors ()
  (flet ((gone (&rest frames)
           (let ((peer (started)))
             (goaway (apply #'exchange peer (mapcar (lambda (f) (if (functionp f) (funcall f peer) f)) frames))))))
    (check "RFC 9113 §5.1.1, RFC 9113 §5.1, RFC 9113 §6.10, RFC 9113 §8.4, RFC 9113 §4.3: connection errors: HEADERS on an even stream, a stream opened below one already opened, DATA on an idle stream, a frame inside a field block, CONTINUATION with none open, PUSH_PROMISE from a client, a field block HPACK cannot decode (COMPRESSION_ERROR)"
           (list "PROTOCOL_ERROR" "PROTOCOL_ERROR" "PROTOCOL_ERROR" "PROTOCOL_ERROR" "PROTOCOL_ERROR" "PROTOCOL_ERROR" "COMPRESSION_ERROR")
           (list (gone (lambda (p) (list :headers :stream-identifier 2 :end_headers-flag 1 :end_stream-flag 1
                                         :field-block-fragment (request-block p ":path" "/"))))
                 (gone (lambda (p) (list :headers :stream-identifier 5 :end_headers-flag 1 :end_stream-flag 1
                                         :field-block-fragment (request-block p ":path" "/")))
                       (lambda (p) (list :headers :stream-identifier 3 :end_headers-flag 1 :end_stream-flag 1
                                         :field-block-fragment (request-block p ":path" "/"))))
                 (gone (list :data :stream-identifier 1 :data (octets 1)))
                 (gone (lambda (p) (list :headers :stream-identifier 1 :field-block-fragment (request-block p ":path" "/")))
                       (list :ping :opaque-data (octets 0 0 0 0 0 0 0 0)))
                 (gone (list :continuation :stream-identifier 1 :end_headers-flag 1 :field-block-fragment (octets #x82)))
                 (gone (list :push-promise :stream-identifier 1 :promised-stream-id 2 :end_headers-flag 1
                             :field-block-fragment (octets #x82)))
                 (gone (list :headers :stream-identifier 1 :end_headers-flag 1 :end_stream-flag 1
                             :field-block-fragment (octets #x80)))))
    (check "RFC 9113 §6.5.2: settings out of range end the connection: SETTINGS_ENABLE_PUSH 2 and SETTINGS_MAX_FRAME_SIZE 100 PROTOCOL_ERROR, SETTINGS_INITIAL_WINDOW_SIZE 2^31 FLOW_CONTROL_ERROR"
           (list "PROTOCOL_ERROR" "PROTOCOL_ERROR" "FLOW_CONTROL_ERROR")
           (list (gone '(:settings :setting ((:identifier 2 :value 2))))
                 (gone '(:settings :setting ((:identifier 5 :value 100))))
                 (gone '(:settings :setting ((:identifier 4 :value #x80000000))))))
    (check "RFC 9113 §6.9: a WINDOW_UPDATE of 0 on the connection ends it; past 2^31-1, FLOW_CONTROL_ERROR"
           (list "PROTOCOL_ERROR" "FLOW_CONTROL_ERROR")
           (list (gone '(:window-update :stream-identifier 0 :window-size-increment 0))
                 (gone '(:window-update :stream-identifier 0 :window-size-increment #x7fffffff))))))

(defun check-stream-errors ()
  (let ((peer (started)))
    (exchange peer (list :headers :stream-identifier 1 :end_headers-flag 1 :end_stream-flag 1
                         :field-block-fragment (request-block peer ":path" "/")))
    (check "RFC 9113 §6.9: a WINDOW_UPDATE of 0 on a stream a stream PROTOCOL_ERROR; a stream depending on itself a stream PROTOCOL_ERROR (RFC 9113 §5.3.1); a PRIORITY frame not 5 octets a stream FRAME_SIZE_ERROR (RFC 9113 §6.3); the connection going on"
           (list "PROTOCOL_ERROR" "PROTOCOL_ERROR" "FRAME_SIZE_ERROR" '("200" "GET /after 0"))
           (list (answer (exchange peer (list :headers :stream-identifier 3 :end_headers-flag 1
                                              :field-block-fragment (request-block peer ":method" "POST" ":path" "/"))
                                   '(:window-update :stream-identifier 3 :window-size-increment 0))
                         3)
                 (answer (exchange peer '(:priority :stream-identifier 5 :exclusive 0 :stream-dependency 5 :weight 1)) 5)
                 (answer (exchange peer (octets 0 0 4 2 0 0 0 0 7 0 0 0 1)) 7)
                 (answer (exchange peer (list :headers :stream-identifier 9 :end_headers-flag 1 :end_stream-flag 1
                                              :field-block-fragment (request-block peer ":path" "/after")))
                         9))))
  (let ((peer (started :settings '(("SETTINGS_MAX_CONCURRENT_STREAMS" . 1)))))
    (check "RFC 9113 §5.1.2: a stream past SETTINGS_MAX_CONCURRENT_STREAMS (1) refused, REFUSED_STREAM, its field block still decoded: the next request on the same HPACK state answered"
           (list "REFUSED_STREAM" '("200" "GET /second 0"))
           (list (answer (exchange peer (list :headers :stream-identifier 1 :end_headers-flag 1
                                              :field-block-fragment (request-block peer ":method" "POST" ":path" "/"))
                                   (list :headers :stream-identifier 3 :end_headers-flag 1 :end_stream-flag 1
                                         :field-block-fragment (request-block peer ":path" "/refused")))
                         3)
                 (answer (exchange peer (list :data :stream-identifier 1 :data (octets) :end_stream-flag 1)
                                   (list :headers :stream-identifier 5 :end_headers-flag 1 :end_stream-flag 1
                                         :field-block-fragment (request-block peer ":path" "/second")))
                         5)))))

(defun check-closed-streams ()
  "RFC 9113 §5.1's frames on streams the peer has ended, as h2spec's
http2/5.1/12 found them (plan-0005 S2), and HEADERS depending on itself
(h2spec's http2/5.3.1/1)."
  (flet ((ended (frame)
           ;; stream 1 ended both ways (a GET answered whole), then FRAME on it
           (let ((peer (started)))
             (exchange peer (list :headers :stream-identifier 1 :end_headers-flag 1 :end_stream-flag 1
                                  :field-block-fragment (request-block peer ":path" "/")))
             (goaway (exchange peer (if (eq frame :headers)
                                        (list :headers :stream-identifier 1 :end_headers-flag 1 :end_stream-flag 1
                                              :field-block-fragment (request-block peer ":path" "/again"))
                                        '(:data :stream-identifier 1 :data #(1))))))))
    (check "RFC 9113 §5.1: HEADERS, and DATA, on a stream both sides ended with END_STREAM a connection error STREAM_CLOSED"
           '("STREAM_CLOSED" "STREAM_CLOSED")
           (list (ended :headers) (ended :data))))
  (let ((peer (started :client-settings '((:identifier 4 :value 10)))))
    (exchange peer (list :headers :stream-identifier 1 :end_headers-flag 1 :end_stream-flag 1
                         :field-block-fragment (request-block peer ":path" "/big")))
    (check "RFC 9113 §5.1: HEADERS on a stream half-closed (remote), its response still held by the window, a stream error STREAM_CLOSED, the connection going on"
           '("STREAM_CLOSED" nil)
           (let ((summary (exchange peer (list :headers :stream-identifier 1 :end_headers-flag 1 :end_stream-flag 1
                                               :field-block-fragment (request-block peer ":path" "/again")))))
             (list (answer summary 1) (goaway summary)))))
  (let ((peer (started)))
    (check "RFC 9113 §5.1: after this side's RST_STREAM, the peer's DATA on that stream ignored; the next request answered"
           '("PROTOCOL_ERROR" () ("200" "GET /next 0"))
           (list (answer (exchange peer (list :headers :stream-identifier 1 :end_headers-flag 1
                                              :field-block-fragment (request-block peer ":method" "POST" ":path" "/" "X-Upper" "1")))
                         1)
                 (exchange peer '(:data :stream-identifier 1 :data #(1 2 3) :end_stream-flag 1))
                 (answer (exchange peer (list :headers :stream-identifier 3 :end_headers-flag 1 :end_stream-flag 1
                                              :field-block-fragment (request-block peer ":path" "/next")))
                         3))))
  (let ((peer (started)))
    (check "RFC 9113 §5.3.1: HEADERS whose priority makes the stream depend on itself a stream PROTOCOL_ERROR, its field block still decoded: the next request answered"
           '("PROTOCOL_ERROR" ("200" "GET /next 0"))
           (list (answer (exchange peer (list :headers :stream-identifier 1 :priority-flag 1 :exclusive 0 :stream-dependency 1
                                              :weight 16 :end_headers-flag 1 :end_stream-flag 1
                                              :field-block-fragment (request-block peer ":path" "/" "x-seen" "once")))
                         1)
                 (answer (exchange peer (list :headers :stream-identifier 3 :end_headers-flag 1 :end_stream-flag 1
                                              :field-block-fragment (request-block peer ":path" "/next" "x-seen" "once")))
                         3)))))

(defun check-flow-control ()
  (let* ((peer (started :client-settings '((:identifier 4 :value 1000))))
         (first (exchange peer (list :headers :stream-identifier 1 :end_headers-flag 1 :end_stream-flag 1
                                     :field-block-fragment (request-block peer ":path" "/big"))))
         (sent (lambda (summary) (reduce #'+ (remove :data summary :key #'first :test-not #'eq)
                                         :key (lambda (s) (length (third s)))))))
    (check "RFC 9113 §6.9.1, RFC 9113 §6.9.2: a response held to the client's 1,000-octet stream window; 30,000 more on a WINDOW_UPDATE; the rest when SETTINGS_INITIAL_WINDOW_SIZE rises, every stream's window moving by the change; then held to the connection's 65,535 in all; the remaining 34,465 in three DATA frames of at most 16,384 once the connection's window allows, the last ending the stream"
           (list 1000 30000 34535 '(nil nil t))
           (list (funcall sent first)
                 (funcall sent (exchange peer '(:window-update :stream-identifier 1 :window-size-increment 30000)))
                 (funcall sent (exchange peer '(:settings :setting ((:identifier 4 :value 1000000)))))
                 (mapcar #'fourth (remove :data (exchange peer '(:window-update :stream-identifier 0 :window-size-increment 100000))
                                          :key #'first :test-not #'eq)))))
  (let ((peer (started :settings '(("SETTINGS_INITIAL_WINDOW_SIZE" . 100)))))
    (check "RFC 9113 §6.9.1: DATA past the stream's window this side announced (100 octets) a stream FLOW_CONTROL_ERROR"
           "FLOW_CONTROL_ERROR"
           (answer (exchange peer (list :headers :stream-identifier 1 :end_headers-flag 1
                                        :field-block-fragment (request-block peer ":method" "POST" ":path" "/"))
                             (list :data :stream-identifier 1 :data (make-array 101 :element-type '(unsigned-byte 8) :initial-element 0)))
                   1)))
  (let* ((peer (started))
         (updates (apply #'exchange peer
                         (list :headers :stream-identifier 1 :end_headers-flag 1
                               :field-block-fragment (request-block peer ":method" "POST" ":path" "/up"))
                         (append (loop repeat 6 collect (list :data :stream-identifier 1
                                                              :data (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 1)))
                                 (list (list :data :stream-identifier 1 :data (octets) :end_stream-flag 1))))))
    (check "RFC 9113 §6.9: 98,304 octets sent up, over the 65,535 both windows begin with, taken because the server gave both windows back as it read"
           (list '("200" "POST /up 98304") t t)
           (list (answer updates 1)
                 (and (find-if (lambda (s) (and (eq (first s) :window-update) (eql (second s) 0))) updates) t)
                 (and (find-if (lambda (s) (and (eq (first s) :window-update) (eql (second s) 1))) updates) t)))))

(defun curl (&rest arguments)
  "curl's output for ARGUMENTS, run by the shell, and its exit status. Its
first transfer is bounded at 60 s, so a curl that hangs (the internal record of 2026-12-17
probe's did once, on the x86-64 Linux machine) fails its cell instead of holding the gate."
  (multiple-value-bind (output error status)
      (uiop:run-program (list "sh" "-c" (format nil "curl --max-time 60 ~{~a~^ ~}" arguments))
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore error))
    (values (string-trim '(#\Newline) output) status)))

(defun check-curl ()
  ;; CURL runs it by the shell: a POSIX host's
  (if (not (and (harness-os:posix-host-p)
                (program "curl")
                (ignore-errors (search "HTTP2" (uiop:run-program (list (program "curl") "-V") :output :string)))))
      (skip "curl with prior knowledge" "no curl with HTTP/2, or no POSIX shell")
      (let* ((server (start-http2-server 'echo-handler))
             (url (format nil "http://127.0.0.1:~d" (http2-server-port server)))
             (body (uiop:with-temporary-file (:pathname p :keep t :element-type '(unsigned-byte 8) :stream s)
                     (write-sequence (make-array 300000 :element-type '(unsigned-byte 8) :initial-element 3) s)
                     p)))
        (unwind-protect
             (check "RFC 9113 §3.3: curl (nghttp2) with prior knowledge over TCP: a GET as HTTP/2; a 300,000-octet POST; the 100,000-octet response; four requests at once on one connection"
                    (list "2 200 GET /hello 0" "POST /up 300000" "100000"
                          (list '(8 8 8 100000) 1 t))
                    (list (curl "-s --http2-prior-knowledge -w '%{http_version} %{http_code} ' -o /dev/null" (format nil "~a/hello" url)
                                "; curl -s --http2-prior-knowledge" (format nil "~a/hello" url))
                          (curl "-s --http2-prior-knowledge --data-binary" (format nil "@~a" (uiop:native-namestring body)) (format nil "~a/up" url))
                          (curl "-s --http2-prior-knowledge" (format nil "~a/big" url) "| wc -c | tr -d ' '")
                          ;; each line: version, status, connections opened, size
                          (let ((lines (mapcar (lambda (line) (cl-ppcre:split " " line))
                                               (cl-ppcre:split "\\n" (curl "-s -Z --http2-prior-knowledge"
                                                                          (format nil "-w '%{http_version} %{http_code} %{num_connects} %{size_download}\\n' -o /dev/null ~a/a -o /dev/null ~a/b -o /dev/null ~a/c -o /dev/null ~a/big" url url url url))))))
                            (list (sort (mapcar (lambda (l) (parse-integer (fourth l))) lines) #'<)
                                  (reduce #'+ lines :key (lambda (l) (parse-integer (third l))))
                                  (every (lambda (l) (and (equal (first l) "2") (equal (second l) "200"))) lines)))))
          (stop-http2-server server)
          (delete-file body)))))

(defun run-h3 ()
  "H3: the connection. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-prefaces #'check-requests #'check-malformed #'check-semantics #'check-connection-errors
                      #'check-stream-errors #'check-closed-streams #'check-flow-control #'check-curl))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&H3: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))

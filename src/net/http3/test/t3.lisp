;;;; http3/test/t3.lisp — T3: interoperation over HTTP/3 (plan-0006 S3).
;;;; The server against curl --http3-only (ngtcp2 and nghttp3), the client
;;;; against caddy (quic-go): every method, ten megabytes each way, fifty
;;;; requests at once. H6's tools find the programs; one that is absent
;;;; leaves its checks not run, and says so.

(in-package #:cl-selvedge-http3-test)

(defun curl-h3 (curl dir port control &rest arguments)
  "curl --http3-only's output for the command line CONTROL formatted with
ARGUMENTS, the server at PORT named localhost and found at 127.0.0.1, its
certificate checked against DIR's cert.pem."
  (selvedge-http2-test::shell "~a -s --http3-only --cacert ~acert.pem --resolve localhost:~d:127.0.0.1 ~?"
                              curl dir port control arguments))

(defun check-server-against-curl ()
  "curl --http3-only against the server, its certificate verified: each
method of RFC 9110 §9.3 but CONNECT and TRACE, and HEAD; ten megabytes up
by POST and by PUT, ten down octet for octet; fifty transfers at once on
one connection (curl --parallel)."
  (let ((curl (selvedge-http2-test::tool "curl" "/opt/homebrew/opt/curl/bin/curl")))
    (if (not (and curl (selvedge-http2-test::tool "openssl") (search "HTTP3" (selvedge-http2-test::shell "~a -V" curl))))
        (skip "curl against the server over HTTP/3" "no curl with HTTP/3, or no POSIX shell")
        (selvedge-http2-test::call-with-scratch
         (lambda (dir)
           (let* ((port (+ *t2-port* 1))
                  (server (start-http3-server 'selvedge-http2-test::echo-handler :port port
                                              :certificate-file (format nil "~acert.pem" dir)
                                              :key-file (format nil "~akey.pem" dir)))
                  (url (format nil "https://localhost:~d" port))
                  (size (* 10 1048576))
                  (up (selvedge-http2-test::write-octets (format nil "~aup" dir) (selvedge-http2-test::pattern-octets size))))
             (unwind-protect
                  (progn
                    (check "RFC 9110 §9.3, RFC 9114 §4.1: curl --http3-only: GET, POST, PUT, DELETE, OPTIONS and PATCH answered over HTTP/3; HEAD with no content"
                           (append (loop for m in '("GET" "POST" "PUT" "DELETE" "OPTIONS" "PATCH")
                                         collect (format nil "~a /m 0 3 200" m))
                                   (list "3 200 0"))
                           (append (loop for m in '("GET" "POST" "PUT" "DELETE" "OPTIONS" "PATCH")
                                         collect (curl-h3 curl dir port "-X ~a -w ' %{http_version} %{http_code}' ~a/m" m url))
                                   (list (curl-h3 curl dir port "--head -o /dev/null -w '%{http_version} %{http_code} %{size_download}' ~a/m" url))))
                    (check "RFC 9114 §4.1, RFC 9000 §4: curl --http3-only: ten megabytes up by POST and by PUT, received whole; ten down, octet for octet"
                           (list (format nil "POST /up ~d" size) (format nil "PUT /up ~d" size) t)
                           (list (curl-h3 curl dir port "--max-time 60 --data-binary @~a ~a/up" up url)
                                 (curl-h3 curl dir port "--max-time 60 -T ~a ~a/up" up url)
                                 (progn (curl-h3 curl dir port "--max-time 60 -o ~adown ~a/bytes/~d" dir url size)
                                        (equalp (selvedge-http2-test::file-octets (format nil "~adown" dir))
                                                (selvedge-http2-test::pattern-octets size)))))
                    ;; without --parallel-immediate curl waits for its first
                    ;; connection and multiplexes the rest on it
                    (let ((lines (uiop:split-string
                                  (curl-h3 curl dir port "--max-time 60 --parallel --parallel-max 50 -w '%{http_code} %{size_download} %{num_connects}\\n' ~{-o /dev/null ~a ~}"
                                           (loop for i below 50 collect (format nil "~a/bytes/~d" url (+ 65536 i))))
                                  :separator '(#\Newline))))
                      (check "RFC 9114 §4.1, RFC 9000 §2.1: curl --parallel: fifty requests at once on one connection, every one answered 200 and whole"
                             (list (loop for i below 50 collect (format nil "200 ~d" (+ 65536 i))) 1)
                             (list (sort (mapcar (lambda (line) (subseq line 0 (position #\Space line :from-end t))) lines)
                                         #'< :key (lambda (s) (parse-integer s :start 4)))
                                   (count-if (lambda (line) (string/= (subseq line (1+ (position #\Space line :from-end t))) "0"))
                                             lines)))))
               (stop-http3-server server :grace 0))))))))

(defun check-client-against-caddy ()
  "The client against caddy's HTTP/3, its certificate verified: GET and
HEAD of a ten-megabyte file; each method but CONNECT and TRACE, and ten
megabytes POSTed, through caddy's proxy to our echo server; fifty threads
on the one connection, each GETting a quarter megabyte."
  (selvedge-http2-test::call-with-caddy
   (lambda (dir port admin anchors)
     (declare (ignore admin))
     (let* ((size (* 10 1048576))
            (large (selvedge-http2-test::pattern-octets size))
            (quarter (selvedge-http2-test::pattern-octets 262144)))
       (selvedge-http2-test::write-octets (format nil "~adocs/large" dir) large)
       (selvedge-http2-test::write-octets (format nil "~adocs/quarter" dir) quarter)
       (let ((client (http3-connect #(127 0 0 1) port :host "localhost" :anchors anchors)))
         (unwind-protect
              (flet ((ask (method path &optional content)
                       (let* ((response (http:fetch client (http:make-request :method method :path path
                                                                              :content (or content (octets)))
                                                    :timeout 60))
                              (got (http:response-content response)))
                         (list (http:response-status response)
                               (cond ((zerop (length got)) 0)
                                     ((equalp got large) :large)
                                     ((< (length got) 200) (http:content-text got))
                                     (t (length got)))))))
                (check "RFC 9114 §4.1, RFC 9110 §9.3: the client against caddy over HTTP/3: GET and HEAD of ten megabytes; GET, POST, PUT, DELETE, OPTIONS and PATCH by its proxy; HEAD by it; ten megabytes POSTed by it, received whole"
                       (list '(200 :large) '(200 0)
                             '(200 "GET /echo/m 0") '(200 "POST /echo/m 0") '(200 "PUT /echo/m 0") '(200 "DELETE /echo/m 0")
                             '(200 "OPTIONS /echo/m 0") '(200 "PATCH /echo/m 0") '(200 0)
                             (list 200 (format nil "POST /echo/up ~d" size)))
                       (append (list (ask "GET" "/large") (ask "HEAD" "/large"))
                               (loop for m in '("GET" "POST" "PUT" "DELETE" "OPTIONS" "PATCH") collect (ask m "/echo/m"))
                               (list (ask "HEAD" "/echo/m") (ask "POST" "/echo/up" large))))
                (check "RFC 9114 §4.1, RFC 9000 §2.1: the client against caddy: fifty threads on one connection, each GETting a quarter megabyte, every one whole"
                       (make-list 50 :initial-element t)
                       (mapcar #'sb-thread:join-thread
                               (loop repeat 50
                                     collect (sb-thread:make-thread
                                              (lambda ()
                                                (ignore-errors
                                                 (equalp quarter (http:response-content
                                                                  (http:fetch client (http:make-request :path "/quarter") :timeout 60))))))))))
           (http3-close client)))))
   "the client against caddy over HTTP/3"))

(defun check-stream-allowance ()
  "Our server lets a client have a hundred requests open at once
(RFC 9114 §6.1), and raises the limit as they are opened: its
initial_max_streams_bidi, and two hundred requests from a hundred threads
on one connection of our client, every one answered."
  (let* ((port (+ *t2-port* 2))
         (server (start-http3-server 'selvedge-http2-test::echo-handler :port port)))
    (unwind-protect
         (let ((client (http3-connect #(127 0 0 1) port :host "localhost" :verify nil)))
           (unwind-protect
                (progn
                  (check "RFC 9114 §6.1, RFC 9000 §18.2: the server's initial_max_streams_bidi is 100"
                         100 (getf (q::conn-client-parameters (http3-client-connection client)) :initial-max-streams-bidi))
                  (check "RFC 9114 §6.1, RFC 9000 §4.6: a hundred threads, two requests each, on one connection: every one answered, the limit raised past 100"
                         (list (make-list 100 :initial-element '(200 200)) t)
                         (list (mapcar #'sb-thread:join-thread
                                       (loop for i below 100
                                             collect (let ((i i))
                                                       (sb-thread:make-thread
                                                        (lambda ()
                                                          (loop repeat 2
                                                                collect (ignore-errors
                                                                         (let ((response (http:fetch client (http:make-request :path (format nil "/bytes/~d" (+ 1000 i)))
                                                                                                     :timeout 60)))
                                                                           (and (= (length (http:response-content response)) (+ 1000 i))
                                                                                (http:response-status response))))))))))
                               (>= (q::peer-stream-limit (http3-client-connection client) :bidi) 200))))
             (http3-close client)))
      (stop-http3-server server :grace 0))))

(defun run-t3 ()
  "T3: interoperation over HTTP/3 with curl and caddy. Return the number
passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-stream-allowance #'check-server-against-curl #'check-client-against-caddy))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&T3: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))

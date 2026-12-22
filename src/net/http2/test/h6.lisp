;;;; http2/test/h6.lisp — H6: interoperation (plan-0005 S3). The server
;;;; against curl, nghttp and h2load (nghttp2); the client against nghttpd
;;;; and caddy: every method, a megabyte each way, many streams at once, and
;;;; a server's GOAWAY with a response in flight. Each oracle is a program
;;;; found on this machine; one that is absent leaves its checks not run,
;;;; and says so.

(in-package #:cl-selvedge-http2-test)

(defun tool (name &rest more)
  "The path of the program NAME (or of the first of MORE that exists), as
PROGRAM finds it: where Homebrew, MacPorts and /usr/local put it, else on
PATH; NIL if none, and NIL off a POSIX host, since every cell that uses one
runs it, or OpenSSL for its certificate, by the shell (SHELL)."
  (and (harness-os:posix-host-p) (apply #'program name more)))

(defun shell (control &rest arguments)
  "The output of the shell command CONTROL formatted with ARGUMENTS, less
its last newline, and its exit status."
  (multiple-value-bind (output error status)
      (uiop:run-program (list "sh" "-c" (apply #'format nil control arguments))
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore error))
    (values (string-right-trim '(#\Newline) output) status)))

(defun file-octets (path)
  "The octets of the file at PATH."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun write-octets (path octets)
  "OCTETS written to the file at PATH, which is replaced; PATH."
  (with-open-file (out path :element-type '(unsigned-byte 8) :direction :output :if-exists :supersede)
    (write-sequence octets out))
  path)

(defun call-with-scratch (function)
  "FUNCTION called with a new directory's native name (ending in /) holding
key.pem and cert.pem, an EC P-256 key and a self-signed certificate for
localhost made by OpenSSL; the directory removed after."
  (let* ((dir (format nil "~aselvedge-h6-~36r/" (uiop:native-namestring (uiop:temporary-directory)) (random (expt 36 8))))
         (openssl (tool "openssl")))
    (ensure-directories-exist dir)
    (unwind-protect
         (progn
           (shell "~a req -x509 -newkey ec -pkeyopt ec_paramgen_curve:P-256 -nodes -keyout ~akey.pem -out ~acert.pem -days 2 -subj /CN=localhost -addext subjectAltName=DNS:localhost 2>/dev/null"
                  openssl dir dir)
           (funcall function dir))
      (uiop:delete-directory-tree (pathname dir) :validate t :if-does-not-exist :ignore))))

(defun check-server-against-curl ()
  "curl over TLS with ALPN h2 against the server: each method of RFC 9110
§9.3 but CONNECT and TRACE, a megabyte up by POST and by PUT, a megabyte
down, compared octet for octet."
  (let ((curl (tool "curl" "/opt/homebrew/opt/curl/bin/curl")))
    (if (not (and curl (tool "openssl")))
        (skip "curl against the server" "no curl or OpenSSL, or no POSIX shell")
        (call-with-scratch
         (lambda (dir)
           (let* ((server (start-http2-server 'echo-handler :tls (test-certificate)))
                  (url (format nil "https://localhost:~d" (http2-server-port server)))
                  (up (write-octets (format nil "~aup" dir) (pattern-octets 1048576))))
             (unwind-protect
                  (progn
                    (check "RFC 9110 §9.3, RFC 9113 §8.3.1: curl over TLS (ALPN h2): GET, POST, PUT, DELETE, OPTIONS and PATCH answered over HTTP/2; HEAD with no content"
                           (append (loop for m in '("GET" "POST" "PUT" "DELETE" "OPTIONS" "PATCH")
                                         collect (format nil "~a /m 0 2 200" m))
                                   (list "2 200 0"))
                           (append (loop for m in '("GET" "POST" "PUT" "DELETE" "OPTIONS" "PATCH")
                                         collect (shell "~a -sk --http2 -X ~a -w ' %{http_version} %{http_code}' ~a/m" curl m url))
                                   (list (shell "~a -sk --http2 --head -o /dev/null -w '%{http_version} %{http_code} %{size_download}' ~a/m" curl url))))
                    (check "RFC 9113 §6.9: curl over TLS: a megabyte up by POST and by PUT, received whole; a megabyte down, octet for octet"
                           (list "POST /up 1048576" "PUT /up 1048576" t)
                           (list (shell "~a -sk --http2 --data-binary @~a ~a/up" curl up url)
                                 (shell "~a -sk --http2 -T ~a ~a/up" curl up url)
                                 (progn (shell "~a -sk --http2 -o ~adown ~a/bytes/1048576" curl dir url)
                                        (equalp (file-octets (format nil "~adown" dir)) (pattern-octets 1048576))))))
               (stop-http2-server server))))))))

(defun h2load-summary (output)
  "From h2load's OUTPUT, its requests line as (TOTAL DONE SUCCEEDED FAILED
ERRORED) and the count of 2xx statuses."
  (let ((requests (nth-value 1 (cl-ppcre:scan-to-strings
                                "requests: (\\d+) total, \\d+ started, (\\d+) done, (\\d+) succeeded, (\\d+) failed, (\\d+) errored"
                                output)))
        (statuses (nth-value 1 (cl-ppcre:scan-to-strings "status codes: (\\d+) 2xx" output))))
    (list (and requests (map 'list #'parse-integer requests))
          (and statuses (parse-integer (aref statuses 0))))))

(defun check-server-against-nghttp2 ()
  "nghttp and h2load (nghttp2) over TLS against the server: a megabyte up
by POST and by PUT, one down octet for octet; then h2load's 1,000 requests
on four connections, 50 streams at a time on each, and 200 responses of a
quarter megabyte, 20 at a time, the windows shared among them."
  (let ((nghttp (tool "nghttp")) (h2load (tool "h2load")))
    (if (not (and nghttp h2load (tool "openssl")))
        (skip "nghttp and h2load against the server" "no nghttp2 tools, or no POSIX shell")
        (call-with-scratch
         (lambda (dir)
           (let* ((server (start-http2-server 'echo-handler :tls (test-certificate)))
                  (url (format nil "https://localhost:~d" (http2-server-port server)))
                  (up (write-octets (format nil "~aup" dir) (pattern-octets 1048576))))
             (unwind-protect
                  (progn
                    (check "RFC 9113 §6.9: nghttp over TLS: a megabyte up by POST and by PUT, received whole; a megabyte down, octet for octet"
                           (list "POST /up 1048576" "PUT /up 1048576" t)
                           (list (shell "~a -d ~a ~a/up" nghttp up url)
                                 (shell "~a -d ~a -H ':method: PUT' ~a/up" nghttp up url)
                                 (progn (shell "~a ~a/bytes/1048576 > ~adown" nghttp url dir)
                                        (equalp (file-octets (format nil "~adown" dir)) (pattern-octets 1048576)))))
                    (let ((small (shell "~a -n 1000 -c 4 -m 50 ~a/hello 2>&1" h2load url))
                          (large (shell "~a -n 200 -c 2 -m 20 ~a/bytes/262144 2>&1" h2load url)))
                      (format t "~&     h2load, 1,000 small: ~a~%     h2load, 200 of 256 KB: ~a~%"
                              (h2load-summary small) (h2load-summary large))
                      (check "RFC 9113 §5.1.2, §6.9: h2load over TLS: 1,000 requests on four connections 50 streams at a time, and 200 quarter-megabyte responses 20 at a time, every one answered 200"
                             '(((1000 1000 1000 0 0) 1000) ((200 200 200 0 0) 200))
                             (list (h2load-summary small) (h2load-summary large)))))
               (stop-http2-server server))))))))

(defun free-port ()
  "A TCP port on 127.0.0.1 that nothing was listening on a moment ago."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
                (nth-value 1 (sb-bsd-sockets:socket-name socket)))
      (sb-bsd-sockets:socket-close socket))))

(defun await-port (port &key (seconds 10))
  "T once something accepts a TCP connection on 127.0.0.1's PORT; NIL if
nothing does within SECONDS."
  (loop repeat (* seconds 20)
        do (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
             (unwind-protect
                  (when (ignore-errors (sb-bsd-sockets:socket-connect socket #(127 0 0 1) port) t)
                    (return t))
               (sb-bsd-sockets:socket-close socket)))
           (sleep 0.05)))

(defun concurrent-gets (clink path threads)
  "PATH fetched on CLINK by THREADS threads at once: each one's response
content, in thread order."
  (mapcar #'sb-thread:join-thread
          (loop repeat threads
                collect (sb-thread:make-thread
                         (lambda ()
                           (http:response-content (http:fetch clink (http:make-request :path path) :timeout 60)))))))

(defun check-client-against-nghttpd ()
  "The client against nghttpd (TLS, ALPN h2, --echo-upload): GET and HEAD
of a megabyte file, the megabyte up by POST and by PUT and echoed back;
then sixteen threads on one concurrent link, each GETting the megabyte."
  (let ((nghttpd (tool "nghttpd")))
    (if (not (and nghttpd (tool "openssl")))
        (skip "the client against nghttpd" "no nghttpd, or no POSIX shell")
        (call-with-scratch
         (lambda (dir)
           (let* ((port (free-port))
                  (megabyte (pattern-octets 1048576))
                  (docroot (format nil "~adocs/" dir))
                  (process (progn (ensure-directories-exist docroot)
                                  (write-octets (format nil "~amegabyte" docroot) megabyte)
                                  (uiop:launch-program (list nghttpd "--echo-upload" "-d" docroot (princ-to-string port)
                                                             (format nil "~akey.pem" dir) (format nil "~acert.pem" dir))
                                                       :output nil :error-output nil)))
                  (anchors (selvedge-quic::load-trust-anchors (format nil "~acert.pem" dir))))
             (unwind-protect
                  (progn
                    (await-port port)
                    (let ((link (open-http2-link "localhost" :port port :anchors anchors)))
                      (unwind-protect
                           (flet ((ask (method &optional content)
                                    (let ((response (http:fetch link (http:make-request :method method :path "/megabyte"
                                                                                        :content (or content (octets))))))
                                      (list (http:response-status response)
                                            (let ((got (http:response-content response)))
                                              (cond ((zerop (length got)) 0)
                                                    ((equalp got megabyte) :megabyte)
                                                    (t (length got))))))))
                             (check "RFC 9113 §6.9, RFC 9110 §9.3: the client against nghttpd: GET and HEAD of a megabyte, a megabyte POSTed and PUT and echoed back whole"
                                    '((200 :megabyte) (200 0) (200 :megabyte) (200 :megabyte))
                                    (list (ask "GET") (ask "HEAD") (ask "POST" megabyte) (ask "PUT" megabyte))))
                        (close-http2-link link)))
                    (let ((clink (open-http2-concurrent-link "localhost" :port port :anchors anchors)))
                      (unwind-protect
                           (check "RFC 9113 §5: the client against nghttpd: sixteen threads on one concurrent link, each GETting the megabyte, every one whole"
                                  (make-list 16 :initial-element t)
                                  (mapcar (lambda (got) (equalp got megabyte)) (concurrent-gets clink "/megabyte" 16)))
                        (close-http2-concurrent-link clink))))
               (ignore-errors (uiop:terminate-process process))
               (ignore-errors (uiop:wait-process process)))))))))

(defun call-with-caddy (function &optional (cell "the client against caddy"))
  "FUNCTION called with DIR, PORT, ADMIN-PORT and ANCHORS while caddy runs
in DIR (its HOME too, so it writes nowhere else) serving DIR/docs/ over TLS
on PORT, and /echo/* by proxy, in HTTP/2 over cleartext, to an
ECHO-HANDLER server of ours; NIL with nothing called when there is no
caddy."
  (let ((caddy (tool "caddy")))
    (if (not (and caddy (tool "openssl")))
        (progn (skip cell "no caddy, or no POSIX shell") nil)
        (call-with-scratch
         (lambda (dir)
           (let* ((port (free-port))
                  (admin (free-port))
                  (echo (start-http2-server 'echo-handler))
                  (caddyfile (format nil "~aCaddyfile" dir))
                  (process nil))
             (unwind-protect
                  (progn
                    (ensure-directories-exist (format nil "~adocs/" dir))
                    (with-open-file (out caddyfile :direction :output :if-exists :supersede)
                      (format out "{~%  admin 127.0.0.1:~d~%  auto_https off~%  storage file_system ~astorage~%  log {~%    output discard~%  }~%}~%~
                                   https://localhost:~d {~%  tls ~acert.pem ~akey.pem~%~
                                   handle /echo/* {~%    reverse_proxy h2c://127.0.0.1:~d~%  }~%~
                                   handle {~%    root * ~adocs~%    file_server~%  }~%}~%"
                              admin dir port dir dir (http2-server-port echo) dir))
                    (setf process (uiop:launch-program (list "env" (format nil "HOME=~a" dir) caddy "run" "--config" caddyfile
                                                             "--adapter" "caddyfile")
                                                       :output nil :error-output (format nil "~acaddy.log" dir)))
                    (unless (await-port port) (error "caddy did not start: ~a" (shell "tail -5 ~acaddy.log" dir)))
                    (funcall function dir port admin (selvedge-quic::load-trust-anchors (format nil "~acert.pem" dir))))
               (when process
                 (ignore-errors (uiop:terminate-process process))
                 (ignore-errors (uiop:wait-process process)))
               (stop-http2-server echo))))))))

(defun check-client-against-caddy ()
  "The client against caddy (TLS, ALPN h2): GET and HEAD of a megabyte
file; each method but CONNECT and TRACE, and a megabyte POSTed, through
caddy's proxy to our echo server; sixteen threads on one concurrent link,
each GETting the megabyte."
  (call-with-caddy
   (lambda (dir port admin anchors)
     (declare (ignore admin))
     (let ((megabyte (pattern-octets 1048576)))
       (write-octets (format nil "~adocs/megabyte" dir) megabyte)
       (let ((link (open-http2-link "localhost" :port port :anchors anchors)))
         (unwind-protect
              (flet ((ask (method path &optional content)
                       (let* ((response (http:fetch link (http:make-request :method method :path path
                                                                            :content (or content (octets)))))
                              (got (http:response-content response)))
                         (list (http:response-status response)
                               (cond ((zerop (length got)) 0)
                                     ((equalp got megabyte) :megabyte)
                                     ((< (length got) 200) (http:content-text got))
                                     (t (length got)))))))
                (check "RFC 9113 §6.9, RFC 9110 §9.3: the client against caddy: GET and HEAD of a megabyte; GET, POST, PUT, DELETE, OPTIONS and PATCH by its proxy; HEAD by it; a megabyte POSTed by it, received whole"
                       '((200 :megabyte) (200 0)
                         (200 "GET /echo/m 0") (200 "POST /echo/m 0") (200 "PUT /echo/m 0") (200 "DELETE /echo/m 0")
                         (200 "OPTIONS /echo/m 0") (200 "PATCH /echo/m 0") (200 0)
                         (200 "POST /echo/up 1048576"))
                       (append (list (ask "GET" "/megabyte") (ask "HEAD" "/megabyte"))
                               (loop for m in '("GET" "POST" "PUT" "DELETE" "OPTIONS" "PATCH") collect (ask m "/echo/m"))
                               (list (ask "HEAD" "/echo/m") (ask "POST" "/echo/up" megabyte)))))
           (close-http2-link link)))
       (let ((clink (open-http2-concurrent-link "localhost" :port port :anchors anchors)))
         (unwind-protect
              (check "RFC 9113 §5: the client against caddy: sixteen threads on one concurrent link, each GETting the megabyte, every one whole"
                     (make-list 16 :initial-element t)
                     (mapcar (lambda (got) (equalp got megabyte)) (concurrent-gets clink "/megabyte" 16)))
           (close-http2-concurrent-link clink)))))))

(defun check-goaway-from-caddy ()
  "caddy told to stop (its admin API's /stop) while the client is
receiving a 16 MB file: it sends GOAWAY and finishes what it began, and
the client takes the file whole and records the GOAWAY (RFC 9113 §6.8)."
  (call-with-caddy
   (lambda (dir port admin anchors)
     (let ((large (pattern-octets (* 16 1048576)))
           (clink (open-http2-concurrent-link "localhost" :port port :anchors anchors)))
       (write-octets (format nil "~adocs/large" dir) large)
       (unwind-protect
            (let* ((link (selvedge-http2::http2-concurrent-link-link clink))
                   (client (selvedge-http2::http2-link-client link))
                   (fetcher (sb-thread:make-thread
                             (lambda ()
                               (handler-case (http:response-content (http:fetch clink (http:make-request :path "/large")
                                                                                :timeout 120))
                                 (error (e) (princ-to-string e))))))
                   (started (loop repeat 600
                                  thereis (sb-thread:with-mutex ((selvedge-http2::http2-link-lock link))
                                            (let ((stream (gethash 1 (selvedge-http2::http2-client-streams client))))
                                              (and stream (plusp (length (selvedge-http2::client-stream-body stream)))
                                                   (length (selvedge-http2::client-stream-body stream)))))
                                  do (sleep 0.01)))
                   (stop (shell "curl -s -o /dev/null -w '%{http_code}' -X POST http://127.0.0.1:~d/stop" admin))
                   (got (sb-thread:join-thread fetcher)))
              (format t "~&     caddy stopped after ~a octets of ~d had come (admin ~a); the GOAWAY: ~s~%"
                      started (length large) stop (http2-client-goaway client))
              (check "RFC 9113 §6.8: caddy stopping while a 16 MB response is in flight: its GOAWAY taken, the response received whole"
                     (list t "NO_ERROR" t)
                     (list (and started (< started (length large)) t)
                           (first (http2-client-goaway client))
                           (equalp got large))))
         (close-http2-concurrent-link clink))))
   "caddy's GOAWAY mid-response"))

(defun run-h6 ()
  "H6: interoperation with nghttp2's tools, curl and caddy. Return the
number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-server-against-curl #'check-server-against-nghttp2
                      #'check-client-against-nghttpd #'check-client-against-caddy #'check-goaway-from-caddy))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&H6: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))

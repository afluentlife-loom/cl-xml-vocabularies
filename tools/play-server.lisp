;;;; tools/play-server.lisp — a WARM IMAGE for a play worktree (internal record of 2026-11-15):
;;;; the server loop a pinned image runs, and the client that talks to it.
;;;; Started, used and torn down only through tools/play-worktree.sh (serve,
;;;; eval, load, restart, stop, status), which pins the image to its worktree
;;;; and leak-checks it over its whole life, as it does a cold run.
;;;;
;;;; THE PROTOCOL. A unix socket in the worktree's state directory; one
;;;; request per connection, handled one at a time, in order:
;;;; - the client writes a header line (EVAL PACKAGE, LOAD, PING or STOP),
;;;;   then the body (forms, or a file's absolute path), then half-closes;
;;;; - the server streams the request's output back as it is written, then
;;;;   one last line: "@@PLAY-SERVER ok MS" or "@@PLAY-SERVER error MS".
;;;; A failed request prints its condition and a backtrace and leaves the
;;;; server running; the client exits 1. No server: the client exits 4.
;;;;
;;;; TEARDOWN. The server ends on STOP, or after IDLE-SECONDS with no request
;;;; (so a forgotten server does not outlive its session for long). Either
;;;; way it removes its socket and pid file and quits through the image's
;;;; exit hooks, which write the leak check's attribution.
;;;;
;;;; No dependency beyond SBCL's contribs: the client runs as
;;;;   sbcl --script tools/play-server.lisp --play-server-client SOCKET KIND [ARG]
;;;; and starts in a fraction of a second.

(require :sb-bsd-sockets)
(require :sb-posix)

(defpackage #:play-server
  (:use #:cl)
  (:export #:serve #:client-main))

(in-package #:play-server)

(defparameter *mark* "@@PLAY-SERVER"
  "The last line of every response: the client's exit status rides on it.")

(defun socket-stream (socket)
  (sb-bsd-sockets:socket-make-stream socket :input t :output t :element-type 'character
                                            :external-format :utf-8 :buffering :line))

(defun read-rest (stream)
  "Everything left on STREAM, to the client's half-close."
  (with-output-to-string (o)
    (loop for c = (read-char stream nil) while c do (write-char c o))))

(defun run-request (kind argument body out)
  "Runs one request with OUT as every output stream: KIND :EVAL reads and
   evaluates BODY's forms in package ARGUMENT, printing the last one's values;
   :LOAD loads the file BODY names. :OK, or :ERROR after the condition and a
   backtrace are printed (the server lives on)."
  (let ((*standard-output* out) (*error-output* out) (*trace-output* out)
        (*standard-input* (make-string-input-stream ""))
        (*package* *package*))
    (block request
      (handler-bind ((serious-condition
                       (lambda (c)
                         (format out "~&ERROR (~s): ~a~%" (type-of c) c)
                         (ignore-errors (sb-debug:print-backtrace :count 25 :stream out))
                         (return-from request :error))))
        (ecase kind
          (:eval
           (setf *package* (or (find-package (string-upcase argument))
                               (error "no package ~a in this image" argument)))
           (let ((values '()))
             (with-input-from-string (in body)
               (loop for form = (read in nil in)
                     until (eq form in)
                     do (setf values (multiple-value-list (eval form)))))
             (format out "~&=> ~{~s~^, ~}~%" values)))
          (:load
           (load (string-trim '(#\Space #\Newline #\Return #\Tab) body))))
        :ok))))

(defun handle (socket)
  "One connection: its request run, the mark written. :STOP when it asked the
   server to stop."
  (let* ((stream (socket-stream socket))
         (start (get-internal-real-time))
         (header (or (read-line stream nil) ""))
         (space (position #\Space header))
         (verb (subseq header 0 space))
         (argument (if space (subseq header (1+ space)) ""))
         (body (read-rest stream))
         (outcome :ok))
    (unwind-protect
         (progn
           (cond ((string= verb "EVAL") (setf outcome (run-request :eval argument body stream)))
                 ((string= verb "LOAD") (setf outcome (run-request :load argument body stream)))
                 ((string= verb "PING") (format stream "pid ~d, package ~a~%" (sb-posix:getpid) (package-name *package*)))
                 ((string= verb "STOP") (format stream "stopping~%"))
                 (t (format stream "unknown request ~s~%" verb) (setf outcome :error)))
           (format stream "~&~a ~(~a~) ~d~%" *mark* outcome
                   (round (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second))
           (finish-output stream))
      (ignore-errors (close stream))
      (ignore-errors (sb-bsd-sockets:socket-close socket)))
    (when (string= verb "STOP") :stop)))

(defun serve (socket-path pid-file &key (idle-seconds 3600))
  "Serves requests on the unix socket SOCKET-PATH, one at a time, until a STOP
   or IDLE-SECONDS with none. PID-FILE holds this process's id while it
   serves. Both files are removed however the loop ends."
  (when (probe-file socket-path) (delete-file socket-path))
  ;; a unix socket: SBCL for Windows builds no LOCAL-SOCKET, so the name is
  ;; not read there and the server refuses by name (internal record of 2026-12-19 S2)
  (let ((listener (make-instance #-win32 'sb-bsd-sockets:local-socket
                                 #+win32 (error "play-server: a Unix domain socket (SB-BSD-SOCKETS:LOCAL-SOCKET), which SBCL for Windows does not build")
                                 :type :stream)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind listener socket-path)
           (sb-bsd-sockets:socket-listen listener 8)
           (with-open-file (o pid-file :direction :output :if-exists :supersede)
             (format o "~d~%" (sb-posix:getpid)))
           (format t "~&SERVING ~a pid ~d, idle limit ~ds~%" socket-path (sb-posix:getpid) idle-seconds)
           (finish-output)
           (loop
             (unless (sb-sys:wait-until-fd-usable (sb-bsd-sockets:socket-file-descriptor listener)
                                                  :input idle-seconds)
               (format t "~&IDLE ~ds with no request: stopping~%" idle-seconds)
               (return))
             (let ((connection (sb-bsd-sockets:socket-accept listener)))
               (when (eq :stop (handle connection))
                 (format t "~&STOP requested~%")
                 (return)))))
      (ignore-errors (sb-bsd-sockets:socket-close listener))
      (ignore-errors (delete-file socket-path))
      (ignore-errors (delete-file pid-file))
      (finish-output))))

(defun client-main (arguments)
  "ARGUMENTS: SOCKET KIND [ARG] [BODY]. KIND is EVAL (ARG a package, BODY the
   forms), LOAD (BODY a file's absolute path), PING or STOP. Streams the
   response; exits 0 when it ends ok, 1 on error, 4 with no server."
  (destructuring-bind (socket-path kind &optional (argument "") (body "")) arguments
    (let ((socket (make-instance #-win32 'sb-bsd-sockets:local-socket
                                 #+win32 (error "play-server: a Unix domain socket (SB-BSD-SOCKETS:LOCAL-SOCKET), which SBCL for Windows does not build")
                                 :type :stream)))
      (handler-case (sb-bsd-sockets:socket-connect socket socket-path)
        (error ()
          (format *error-output* "play-server: no server at ~a~%" socket-path)
          (sb-ext:exit :code 4 :abort t)))
      (let ((stream (socket-stream socket)) (status 1))
        (format stream "~a~@[ ~a~]~%" kind (and (plusp (length argument)) argument))
        (write-string body stream)
        (finish-output stream)
        (sb-bsd-sockets:socket-shutdown socket :direction :output)
        (loop for line = (read-line stream nil)
              while line
              do (if (and (>= (length line) (length *mark*)) (string= *mark* line :end2 (length *mark*)))
                     (progn (setf status (if (search " ok " line) 0 1))
                            (format *error-output* "~a~%" line))
                     (write-line line)))
        (finish-output)
        (sb-ext:exit :code status :abort t)))))

(let ((tail (member "--play-server-client" sb-ext:*posix-argv* :test #'string=)))
  "Run as the client: sbcl --script tools/play-server.lisp --play-server-client ..."
  (when tail (client-main (rest tail))))

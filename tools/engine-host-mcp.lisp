;;;; tools/engine-host-mcp.lisp — the engine host's MCP stdio server
;;;; (internal record of 2026-11-18): newline-delimited JSON-RPC 2.0 on stdin and stdout, two
;;;; tools, xml-query and xml-query-mark-wrong, each FORWARDED to the play
;;;; worktree's pinned warm image (tools/engine-host.sh start NAME) over its
;;;; unix socket, in tools/play-server.lisp's protocol. It evaluates nothing
;;;; itself and loads nothing but tools/engine-host-json.lisp, so it starts
;;;; in a fraction of a second and never holds an engine image of its own.
;;;;
;;;;   sbcl --script tools/engine-host-mcp.lisp [--socket SOCKET]
;;;;
;;;; SOCKET defaults to ENGINE_HOST_SOCKET, else the worktree's server socket,
;;;; ROOT/.state/NAME/server.sock for the worktree ROOT/NAME this file is in.
;;;; With no server there, a call answers an error saying how to start one.
;;;; The host is loaded into the image on the first call if it is not there.

(require :sb-bsd-sockets)

(load (merge-pathnames "engine-host-json.lisp" *load-truename*))

(defpackage #:engine-host-mcp
  (:use #:cl #:engine-host-json))

(in-package #:engine-host-mcp)

(defparameter *tools-directory* (make-pathname :name nil :type nil :defaults *load-truename*)
  "This file's directory: the worktree's tools/.")

(defparameter *socket*
  (or (second (member "--socket" sb-ext:*posix-argv* :test #'string=))
      (let ((env (sb-ext:posix-getenv "ENGINE_HOST_SOCKET")))
        (and env (plusp (length env)) env))
      (let* ((dir (pathname-directory *tools-directory*))
             (name (car (last dir 2))))
        (namestring (make-pathname :directory (append (butlast dir 2) (list ".state" name))
                                   :name "server" :type "sock"))))
  "The pinned image's socket.")

(defun forward (forms)
  "FORMS (a string) evaluated in the image, as `play-worktree.sh eval'
   sends them: (values JSON OUTPUT), JSON the text after the image's
   `@@ENGINE-HOST ' line (NIL when it printed none), OUTPUT everything else
   it printed. NIL and a message when no server answers on *SOCKET*."
  ;; a unix socket: SBCL for Windows builds no LOCAL-SOCKET, so the name is
  ;; not read there and the forward refuses by name (internal record of 2026-12-19 S2)
  (let ((socket (make-instance #-win32 'sb-bsd-sockets:local-socket
                               #+win32 (error "engine-host-mcp: a Unix domain socket (SB-BSD-SOCKETS:LOCAL-SOCKET), which SBCL for Windows does not build")
                               :type :stream)))
    (handler-case (sb-bsd-sockets:socket-connect socket *socket*)
      (error ()
        (return-from forward
          (values nil (format nil "no engine host at ~a: start one with tools/engine-host.sh start NAME" *socket*)))))
    (let ((stream (sb-bsd-sockets:socket-make-stream socket :input t :output t :element-type 'character
                                                            :external-format :utf-8 :buffering :full))
          (json nil)
          (output (make-string-output-stream)))
      (unwind-protect
           (progn
             (format stream "EVAL CL-USER~%")
             (write-string forms stream)
             (finish-output stream)
             (sb-bsd-sockets:socket-shutdown socket :direction :output)
             (loop for line = (read-line stream nil)
                   while line
                   do (if (eql 0 (search "@@ENGINE-HOST " line))
                          (setf json (subseq line 14))
                          (write-line line output))))
        (ignore-errors (close stream))
        (ignore-errors (sb-bsd-sockets:socket-close socket)))
      (values json (get-output-stream-string output)))))

(defparameter *tools*
  (vector
   (list :obj
         (cons "name" "xml-query")
         (cons "description" "Run XPath, XQuery or XSLT over an XML file, a member of a zip archive (ARCHIVE!MEMBER, e.g. a .docx part), or — with code_dom — XPath over a Lisp source file's code DOM, in the cl-xml-vocabularies engine's pinned play image. Answers the serialized result (adaptive method; XSLT's own xsl:output), the item count, the time in ms and the W3C error codes; status is ok, error (an answer with W3C codes), host-error or timeout (both logged as gaps). XPath and XQuery see the document element's namespace prefixes. Every request is logged with the core's global state before and after; mark a wrong answer with xml-query-mark-wrong.")
         (cons "inputSchema"
               (list :obj (cons "type" "object")
                     (cons "properties"
                           (list :obj
                                 (cons "target" (list :obj (cons "type" "string") (cons "description" "A file path (relative to the worktree, or absolute), or ARCHIVE!MEMBER; with code_dom, a .lisp file.")))
                                 (cons "language" (list :obj (cons "type" "string") (cons "enum" (vector "xpath" "xquery" "xslt"))))
                                 (cons "text" (list :obj (cons "type" "string") (cons "description" "The expression, the query, or the stylesheet (inline when it begins with <, else a path).")))
                                 (cons "code_dom" (list :obj (cons "type" "boolean") (cons "description" "Query the target as Lisp source through the code DOM (XPath only).")))
                                 (cons "version" (list :obj (cons "type" "string") (cons "enum" (vector "3.1" "4.0"))))))
                     (cons "required" (vector "target" "language" "text")))))
   (list :obj
         (cons "name" "xml-query-mark-wrong")
         (cons "description" "Mark an xml-query answer wrong (by its id): logged as a gap with its reproducer, which tools/host-gaps.lisp lists as a plan seed.")
         (cons "inputSchema"
               (list :obj (cons "type" "object")
                     (cons "properties"
                           (list :obj
                                 (cons "id" (list :obj (cons "type" "string")))
                                 (cons "note" (list :obj (cons "type" "string") (cons "description" "Why the answer is wrong.")))
                                 (cons "expected" (list :obj (cons "type" "string") (cons "description" "The right answer, when known.")))))
                     (cons "required" (vector "id" "note"))))))
  "The two tools, as tools/list answers them.")

(defun call-tool (name arguments)
  "The tools/call result for tool NAME with ARGUMENTS (a JSON object): the
   image's answer as text content, isError when the host could not answer
   (no server, a host-error, a timeout, a mark-wrong of no request)."
  (flet ((arg (key) (let ((v (getk arguments key))) (if (eq v :null) nil v)))
         (result (text error-p)
           (list :obj (cons "content" (vector (list :obj (cons "type" "text") (cons "text" text))))
                 (cons "isError" (if error-p :true :false)))))
    (let ((call (cond ((string= name "xml-query")
                       (format nil "(engine-host:request-json ~s ~s ~s ~s ~s)"
                               (or (arg "target") "") (or (arg "language") "") (or (arg "text") "")
                               (and (member (arg "code_dom") '(:true t)) t) (arg "version")))
                      ((string= name "xml-query-mark-wrong")
                       (format nil "(engine-host:mark-wrong-json ~s ~s ~s)"
                               (or (arg "id") "") (or (arg "note") "") (arg "expected")))
                      (t (return-from call-tool (result (format nil "unknown tool ~a" name) t))))))
      (multiple-value-bind (json output)
          (forward (format nil "(unless (find-package \"ENGINE-HOST\") (load ~s))~%~a"
                           (namestring (merge-pathnames "engine-host.lisp" *tools-directory*)) call))
        (if json
            (let ((answer (read-json json)))
              (result json (or (member (getk answer "status") '("host-error" "timeout") :test #'equal)
                               (getk answer "error"))))
            (result output t))))))

(defun respond (message)
  "The JSON-RPC response to MESSAGE, or NIL for a notification."
  (let ((id (getk message "id" nil))
        (method (getk message "method" ""))
        (params (getk message "params" (list :obj))))
    (when id
      (flet ((ok (result) (list :obj (cons "jsonrpc" "2.0") (cons "id" id) (cons "result" result))))
        (cond ((string= method "initialize")
               (ok (list :obj
                         (cons "protocolVersion" (getk params "protocolVersion" "2024-11-05"))
                         (cons "capabilities" (list :obj (cons "tools" (list :obj))))
                         (cons "serverInfo" (list :obj (cons "name" "engine-host") (cons "version" "0.1.0"))))))
              ((string= method "ping") (ok (list :obj)))
              ((string= method "tools/list") (ok (list :obj (cons "tools" *tools*))))
              ((string= method "tools/call")
               (ok (call-tool (getk params "name" "") (getk params "arguments" (list :obj)))))
              (t (list :obj (cons "jsonrpc" "2.0") (cons "id" id)
                       (cons "error" (list :obj (cons "code" -32601)
                                           (cons "message" (format nil "method not found: ~a" method)))))))))))

(defun main ()
  "Serves stdin to stdout, one JSON-RPC message a line, until stdin ends. A
   line that does not parse is answered with a parse error (id null)."
  (let ((in (sb-sys:make-fd-stream 0 :input t :external-format :utf-8 :buffering :full))
        (out (sb-sys:make-fd-stream 1 :output t :external-format :utf-8 :buffering :full)))
    (loop for line = (read-line in nil)
          while line
          unless (zerop (length (string-trim '(#\Space #\Tab #\Return) line)))
            do (let ((response (handler-case (respond (read-json line))
                                 (error (e)
                                   (list :obj (cons "jsonrpc" "2.0") (cons "id" :null)
                                         (cons "error" (list :obj (cons "code" -32700)
                                                             (cons "message" (princ-to-string e)))))))))
                 (when response
                   (write-json response out)
                   (terpri out)
                   (finish-output out))))))

(main)

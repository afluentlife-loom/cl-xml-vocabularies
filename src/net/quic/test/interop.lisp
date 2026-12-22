;;;; quic/test/interop.lisp — Q3's second implementation: the Mac's own
;;;; QUIC (Network.framework), through test/interop/client.swift, completing
;;;; a handshake with this server. On a Mac with swiftc only.

(in-package #:cl-selvedge-quic-test)

(defun interop-client ()
  "The Swift client, compiled into the compile cache (once per source)."
  (let* ((source (merge-pathnames "test/interop/client.swift" (system-directory "cl-xml-vocabularies/net-quic")))
         (binary (merge-pathnames (format nil "selvedge-quic-client-~a" (subseq (file-sha256 source) 0 12))
                                  (uiop:temporary-directory))))
    (unless (probe-file binary)
      (uiop:run-program (list "swiftc" "-O" (uiop:native-namestring source) "-o" (uiop:native-namestring binary))
                        :error-output :string))
    binary))

(defun check-network-framework (&key (port 4434))
  (if (not (mac-swift-p))
      (skip "Network.framework" "a Mac with swiftc only")
      (let ((endpoint (start-endpoint :port port)))
        (unwind-protect
             (multiple-value-bind (output error status)
                 (uiop:run-program (list (uiop:native-namestring (interop-client)) "127.0.0.1" (princ-to-string port))
                                   :output :string :error-output :string :ignore-error-status t)
               (declare (ignore error))
               (sleep 0.5)
               ;; a connection still open, and the notes of one the endpoint
               ;; has let go (closed, it goes within a tick)
               (let ((logs (append (loop for c being the hash-values of (endpoint-connections endpoint)
                                         append (conn-log c))
                                   (selvedge-quic::endpoint-log endpoint))))
                 (check "RFC 9001: the Mac's own QUIC (Network.framework) completes a handshake with this server: the client ready, its Finished verified here, its close clean"
                        (list 0 t t t)
                        (list status
                              (and (search "READY" output) t)
                              (and (find-if (lambda (l) (search "handshake is confirmed" l)) logs) t)
                              (and (find-if (lambda (l) (search "the client closed: error 0x0" l)) logs) t)))))
          (stop-endpoint endpoint)))))

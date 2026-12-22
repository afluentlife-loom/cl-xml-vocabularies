;;;; quic/src/params.lisp — RFC 9000 §18, Transport Parameter Encoding: what
;;;; each endpoint tells the other of its limits, carried in TLS's
;;;; quic_transport_parameters extension (tls.lisp).
;;;;
;;;; The encoding is declared as §18 draws it (layout.lisp), and
;;;; +TRANSPORT-PARAMETER-IDS+ is §22.3's Table 6, value for value, with
;;;; each parameter's kind of value from §18.2; and the DATAGRAM extension's
;;;; max_datagram_frame_size (0x20), which its RFC registers.

(in-package #:cl-selvedge-quic)

(defparameter +transport-parameter+
  '(("Transport Parameter ID" "i")
    ("Transport Parameter Length" "i")
    ("Transport Parameter Value" ".." :length "Transport Parameter Length"))
  "§18.")

(defparameter +transport-parameters+
  '(("Transport Parameter" ".." :count t :layout +transport-parameter+))
  "§18: transport parameters one after another.")

(defparameter +preferred-address+
  '(("IPv4 Address" "32") ("IPv4 Port" "16") ("IPv6 Address" "128") ("IPv6 Port" "16")
    ("Connection ID Length" "8") ("Connection ID" ".." :length "Connection ID Length")
    ("Stateless Reset Token" "128"))
  "§18.2's preferred_address.")

(defparameter +transport-parameter-ids+
  '(("0x00" "original_destination_connection_id" :octets :server)
    ("0x01" "max_idle_timeout" :integer)
    ("0x02" "stateless_reset_token" :octets :server)
    ("0x03" "max_udp_payload_size" :integer)
    ("0x04" "initial_max_data" :integer)
    ("0x05" "initial_max_stream_data_bidi_local" :integer)
    ("0x06" "initial_max_stream_data_bidi_remote" :integer)
    ("0x07" "initial_max_stream_data_uni" :integer)
    ("0x08" "initial_max_streams_bidi" :integer)
    ("0x09" "initial_max_streams_uni" :integer)
    ("0x0a" "ack_delay_exponent" :integer)
    ("0x0b" "max_ack_delay" :integer)
    ("0x0c" "disable_active_migration" :flag)
    ("0x0d" "preferred_address" :preferred-address :server)
    ("0x0e" "active_connection_id_limit" :integer)
    ("0x0f" "initial_source_connection_id" :octets)
    ("0x10" "retry_source_connection_id" :octets :server)
    ("0x20" "max_datagram_frame_size" :integer))
  "§22.3's Table 6 (and RFC 9221's 0x20): each parameter's ID, its name,
its kind of value (§18.2: a variable-length integer, octets, nothing, or a
preferred address), and :SERVER when only a server may send it.")

(defun parameter-entry (id)
  (find id +transport-parameter-ids+ :key (lambda (e) (parse-integer (first e) :start 2 :radix 16))))

(defun parameter-keyword (name) (intern (string-upcase (substitute #\- #\_ name)) :keyword))

(defun parameter-error (format &rest arguments)
  (error 'quic-error :code (transport-error-code "TRANSPORT_PARAMETER_ERROR")
                     :reason (apply #'format nil format arguments)))

(defun decode-transport-parameters (octets &key (from :client))
  "The transport parameters in OCTETS, sent by FROM (:client or :server),
as a plist of each one known, by its name (:max-idle-timeout); unknown ones
left out (§18.1). Two of one ID, a value that is not of its kind, one only a
server may send from a client, or a value §18.2 forbids, is
TRANSPORT_PARAMETER_ERROR (§7.4)."
  (let ((seen '()) (parameters '()))
    (dolist (p (getf (handler-case (decode-layout +transport-parameters+ octets)
                       (quic-error (e) (parameter-error "~a" (quic-error-reason e))))
                     :transport-parameter))
      (let* ((id (getf p :transport-parameter-id))
             (value (getf p :transport-parameter-value))
             (entry (parameter-entry id)))
        (when (member id seen) (parameter-error "parameter 0x~x twice (§7.4)" id))
        (push id seen)
        (when entry
          (destructuring-bind (hex name kind &optional server-only) entry
            (declare (ignore hex))
            (when (and server-only (eq from :client)) (parameter-error "a client sent ~a (§18.2)" name))
            (let ((decoded (ecase kind
                             (:octets value)
                             (:flag (if (zerop (length value)) t (parameter-error "~a has a value" name)))
                             (:integer (multiple-value-bind (n next)
                                           (handler-case (decode-varint value) (error () (parameter-error "~a is not an integer" name)))
                                         (unless (= next (length value)) (parameter-error "~a is not one integer" name))
                                         n))
                             (:preferred-address (handler-case (decode-layout +preferred-address+ value)
                                                   (quic-error () (parameter-error "~a is malformed" name)))))))
              (check-parameter name decoded)
              (setf parameters (append parameters (list (parameter-keyword name) decoded))))))))
    parameters))

(defun check-parameter (name value)
  "§18.2's limits on a parameter's value."
  (flet ((limit (test what) (unless test (parameter-error "~a ~a (§18.2)" name what))))
    (cond ((string= name "max_udp_payload_size") (limit (>= value 1200) "below 1200"))
          ((string= name "ack_delay_exponent") (limit (<= value 20) "above 20"))
          ((string= name "max_ack_delay") (limit (< value (expt 2 14)) "of 2^14 or more"))
          ((string= name "active_connection_id_limit") (limit (>= value 2) "below 2"))
          ((member name '("initial_max_streams_bidi" "initial_max_streams_uni") :test #'string=)
           (limit (<= value (expt 2 60)) "above 2^60"))
          ((string= name "stateless_reset_token") (limit (= (length value) 16) "not 16 octets")))))

(defun encode-transport-parameters (parameters)
  "PARAMETERS, a plist as DECODE-TRANSPORT-PARAMETERS gives, encoded."
  (encode-layout +transport-parameters+
                 (list :transport-parameter
                       (loop for (key value) on parameters by #'cddr
                             collect (let ((entry (find key +transport-parameter-ids+
                                                        :key (lambda (e) (parameter-keyword (second e))))))
                                       (unless entry (error "No transport parameter ~s." key))
                                       (let ((data (ecase (third entry)
                                                     (:octets value)
                                                     (:flag (make-octets 0))
                                                     (:integer (encode-varint value))
                                                     (:preferred-address (encode-layout +preferred-address+ value)))))
                                         (list :transport-parameter-id (parse-integer (first entry) :start 2 :radix 16)
                                               :transport-parameter-length (length data)
                                               :transport-parameter-value data)))))))

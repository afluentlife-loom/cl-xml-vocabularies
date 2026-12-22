;;;; http3/src/fields.lisp — what makes an HTTP/3 field section well formed
;;;; (RFC 9114 §4.2, RFC 9114 §4.3), and selvedge-http's requests and
;;;; responses as field sections and back.

(in-package #:cl-selvedge-http3)

(defun pseudo-header-p (name)
  "Whether NAME is a pseudo-header field's, beginning with a colon (RFC 9114 §4.3)."
  (and (plusp (length name)) (char= (char name 0) #\:)))

(defun field-section-problem (fields kind)
  "What makes FIELDS, each (NAME . VALUE), malformed as a field section of
KIND (:REQUEST, :RESPONSE or :TRAILERS), or NIL when nothing does
(RFC 9114 §4.1.2). RFC 9114 §4.2: names in lower case; no field specific
to a connection, nor TE but \"trailers\". RFC 9114 §4.3: pseudo-header
fields before the regular ones, only those of KIND, none twice, and none in
trailers; RFC 9114 §4.3.1: a request's :method, :scheme and :path
(CONNECT's :method and :authority), and for http and https an authority, in
:authority or Host, not empty and the same in both; RFC 9114 §4.3.2: a
response's :status."
  (let ((allowed (ecase kind
                   (:request '(":method" ":scheme" ":authority" ":path"))
                   (:response '(":status"))
                   (:trailers '())))
        (seen-regular nil) (pseudo '()))
    (dolist (field fields)
      (let ((name (car field)))
        (when (some #'upper-case-p name)
          (return-from field-section-problem (format nil "the field name ~s is not in lower case" name)))
        (cond ((pseudo-header-p name)
               (cond (seen-regular
                      (return-from field-section-problem (format nil "the pseudo-header field ~a after a regular one" name)))
                     ((not (member name allowed :test #'string=))
                      (return-from field-section-problem
                        (format nil "the pseudo-header field ~a in ~(~a~)" name
                                (if (eq kind :trailers) "trailers" (format nil "a ~(~a~)" kind)))))
                     ((member name pseudo :test #'string=)
                      (return-from field-section-problem (format nil "the pseudo-header field ~a twice" name))))
               (push name pseudo))
              (t
               (setf seen-regular t)
               (when (member name '("connection" "proxy-connection" "keep-alive" "transfer-encoding" "upgrade")
                             :test #'string=)
                 (return-from field-section-problem (format nil "the connection-specific field ~a" name)))
               (when (and (string= name "te") (string/= (cdr field) "trailers"))
                 (return-from field-section-problem (format nil "TE ~s, not \"trailers\"" (cdr field))))))))
    (flet ((value (name) (cdr (assoc name fields :test #'string=))))
      (case kind
        (:request
         (let ((method (value ":method")))
           (dolist (required (if (equal method "CONNECT") '(":method" ":authority") '(":method" ":scheme" ":path")))
             (unless (member required pseudo :test #'string=)
               (return-from field-section-problem (format nil "no ~a" required))))
           (when (member (value ":scheme") '("http" "https") :test #'equal)
             (let ((authority (value ":authority")) (host (http:field-value fields "host")))
               (cond ((and (null authority) (null host)) "an http(s) request with neither :authority nor Host")
                     ((or (equal authority "") (equal host "")) "an empty :authority or Host")
                     ((and authority host (string/= authority host)) "an :authority and a Host that differ"))))))
        (:response
         (unless (member ":status" pseudo :test #'string=) "no :status"))))))

(defun outgoing-fields (fields)
  "FIELDS as HTTP/3 sends them: names in lower case (RFC 9114 §4.2), and
without the fields specific to a connection, which it must not generate
(RFC 9114 §4.2), nor Host, which :authority stands for (RFC 9114 §4.3.1)."
  (loop for (name . value) in fields
        for lower = (string-downcase name)
        unless (member lower '("connection" "proxy-connection" "keep-alive" "transfer-encoding" "upgrade" "host")
                       :test #'string=)
          collect (cons lower value)))

(defun request-field-section (request)
  "REQUEST's header section as HTTP/3 sends it: :method, :scheme, :authority
and :path (RFC 9114 §4.3.1), then its fields (OUTGOING-FIELDS)."
  (list* (cons ":method" (http:request-method request))
         (cons ":scheme" (http:request-scheme request))
         (cons ":authority" (http:request-authority request))
         (cons ":path" (http:request-path request))
         (outgoing-fields (http:request-fields request))))

(defun response-field-section (response)
  "RESPONSE's header section as HTTP/3 sends it: :status (RFC 9114 §4.3.2),
then its fields (OUTGOING-FIELDS)."
  (cons (cons ":status" (format nil "~d" (http:response-status response)))
        (outgoing-fields (http:response-fields response))))

(defun regular-fields (fields)
  "FIELDS without the pseudo-header fields, the cookie's crumbs joined
again into one line with \"; \" (RFC 9114 §4.2.1)."
  (let* ((regular (remove-if #'pseudo-header-p fields :key #'car))
         (crumbs (http:field-values regular "cookie")))
    (if (rest crumbs)
        (append (remove "cookie" regular :key #'car :test #'string=)
                (list (cons "cookie" (format nil "~{~a~^; ~}" crumbs))))
        regular)))

(defun request-from-fields (fields content trailers)
  "The selvedge-http request a header section FIELDS carries, with CONTENT
and TRAILERS: its method, scheme, authority and path from the
pseudo-header fields (RFC 9114 §4.3.1; the authority from Host when there
is no :authority), its other fields in order (REGULAR-FIELDS)."
  (flet ((pseudo (name) (cdr (assoc name fields :test #'string=))))
    (let ((regular (regular-fields fields)))
      (http:make-request :method (pseudo ":method") :scheme (pseudo ":scheme")
                         :authority (or (pseudo ":authority") (http:field-value regular "host"))
                         :path (pseudo ":path") :fields regular :content content :trailers trailers))))

(defun response-from-fields (fields content trailers)
  "The selvedge-http response a header section FIELDS carries, with CONTENT
and TRAILERS: its status from :status (RFC 9114 §4.3.2), three digits, else
NIL (a malformed response), its other fields in order."
  (let ((status (cdr (assoc ":status" fields :test #'string=))))
    (and status (= (length status) 3) (every #'digit-char-p status)
         (http:make-response :status (parse-integer status) :fields (regular-fields fields)
                             :content content :trailers trailers))))

(defun field-section-size (fields)
  "RFC 9114 §4.2.2: the size of FIELDS as SETTINGS_MAX_FIELD_SECTION_SIZE
counts it, the uncompressed length of each name and value with 32 for each
field."
  (loop for (name . value) in fields sum (+ (length name) (length value) 32)))

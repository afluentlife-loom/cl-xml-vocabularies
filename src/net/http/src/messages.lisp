;;;; http/src/messages.lisp — HTTP's messages as RFC 9110 defines them,
;;;; whatever version carries them: a request (RFC 9110 §6, its target as
;;;; RFC 9110 §7.1 has it: scheme, authority, path) and a response (its
;;;; status, RFC 9110 §15), each with fields (RFC 9110 §5), content
;;;; (RFC 9110 §6.4) and trailers (RFC 9110 §6.5). A field is (NAME . VALUE),
;;;; its name in lower case, as HTTP/2 and HTTP/3 carry it; content is
;;;; octets. A server's application is a handler, a function of a request
;;;; returning a response (ANSWER calls it); a client's call is FETCH, the
;;;; same whichever version's connection it is given.

(in-package #:cl-selvedge-http)

(deftype content () '(simple-array (unsigned-byte 8) (*)))

(defun content-octets (content)
  "CONTENT as octets: NIL as none, a string as its UTF-8."
  (etypecase content
    (null (make-array 0 :element-type '(unsigned-byte 8)))
    (string (sb-ext:string-to-octets content :external-format :utf-8))
    (vector (coerce content 'content))))

(defun content-text (octets)
  "OCTETS, content, read as UTF-8."
  (sb-ext:octets-to-string (coerce octets 'content) :external-format :utf-8))

(defstruct (request (:constructor %make-request))
  "A request (RFC 9110 §6): its method (RFC 9110 §9), its target's scheme,
authority and path (RFC 9110 §7.1: the path with its query; \"*\" for
OPTIONS of the server, none for CONNECT), its fields, content and
trailers."
  (method "GET")
  (scheme "https")
  (authority nil)
  (path "/")
  (fields '())
  (content (content-octets nil))
  (trailers '()))

(defun make-request (&key (method "GET") (scheme "https") authority (path "/") fields content trailers)
  "A request; CONTENT octets, a string (its UTF-8) or NIL."
  (%make-request :method method :scheme scheme :authority authority :path path
                 :fields fields :content (content-octets content) :trailers trailers))

(defstruct (response (:constructor %make-response))
  "A response (RFC 9110 §6): its status code (RFC 9110 §15), fields,
content and trailers."
  (status 200)
  (fields '())
  (content (content-octets nil))
  (trailers '()))

(defun make-response (&key (status 200) fields content trailers)
  "A response; CONTENT octets, a string (its UTF-8) or NIL."
  (%make-response :status status :fields fields :content (content-octets content) :trailers trailers))

(defun tchar-p (char)
  "CHAR may be in a token (RFC 9110 §5.6.2): a digit, a letter, or one of
the fifteen marks the RFC lists."
  (let ((code (char-code char)))
    (or (<= 48 code 57) (<= 65 code 90) (<= 97 code 122)
        (and (find char "!#$%&'*+-.^_`|~") t))))

(defun token-p (string)
  "STRING is a token (RFC 9110 §5.6.2): one tchar or more."
  (and (stringp string) (plusp (length string)) (every #'tchar-p string)))

(defun field-name-p (name)
  "NAME is a field name as this layer holds it: a token (RFC 9110 §5.1),
in lower case, as HTTP/2 and HTTP/3 send every name (the name itself
case-insensitive, RFC 9110 §5.1)."
  (and (token-p name) (notany #'upper-case-p name)))

(defun field-value-p (value)
  "VALUE is a field value (RFC 9110 §5.5): visible characters, obs-text
(octets 80-FF), and space or tab between them, never first or last; so no
CR, LF or NUL, which RFC 9110 §5.5 calls invalid and dangerous, nor any
other control."
  (and (stringp value)
       (every (lambda (char)
                (let ((code (char-code char)))
                  (or (<= 33 code 126) (<= 128 code 255) (= code 32) (= code 9))))
              value)
       (or (zerop (length value))
           (not (or (member (char value 0) '(#\Space #\Tab))
                    (member (char value (1- (length value))) '(#\Space #\Tab)))))))

(defun field-values (fields name)
  "Every value of field NAME in FIELDS, in order (RFC 9110 §5.3: their order
is significant); the name compared without case (RFC 9110 §5.1)."
  (loop for (field-name . value) in fields
        when (string-equal field-name name) collect value))

(defun field-value (fields name)
  "The value of field NAME in FIELDS, its field lines combined as
RFC 9110 §5.3 says, in order and joined by comma and space; NIL when none.
Set-Cookie's lines cannot be combined (RFC 9110 §5.3): read them with
FIELD-VALUES."
  (let ((values (field-values fields name)))
    (cond ((null values) nil)
          ((null (rest values)) (first values))
          ((string-equal name "set-cookie")
           (error "Set-Cookie's ~d lines cannot be combined (RFC 9110 §5.3); read them with FIELD-VALUES."
                  (length values)))
          (t (format nil "~{~a~^, ~}" values)))))

(define-condition http-message-error (error)
  ((reason :initarg :reason :reader http-message-error-reason))
  (:report (lambda (condition stream)
             (format stream "A malformed message: ~a" (http-message-error-reason condition))))
  (:documentation "A message that breaks RFC 9110's rules: the version carrying it
answers as its own RFC says (a stream error PROTOCOL_ERROR in HTTP/2,
H3_MESSAGE_ERROR in HTTP/3)."))

(defun malformed (control &rest arguments)
  (error 'http-message-error :reason (apply #'format nil control arguments)))

(defun content-length (fields)
  "The Content-Length FIELDS give (RFC 9110 §8.6), an integer, or NIL when
they give none. Its value is digits; a list of the same number, which
RFC 9110 §8.6 lets a recipient take as that number, is taken; anything else
is malformed."
  (let ((values (field-values fields "content-length")))
    (when values
      (let ((numbers (loop for value in values
                           append (loop for part in (uiop:split-string value :separator ",")
                                        for digits = (string-trim '(#\Space #\Tab) part)
                                        collect (if (and (plusp (length digits)) (every #'digit-char-p digits))
                                                    (parse-integer digits)
                                                    (malformed "Content-Length ~s is not a number" value))))))
        (unless numbers
          (malformed "Content-Length is empty"))
        (unless (every (lambda (n) (= n (first numbers))) numbers)
          (malformed "Content-Length ~{~a~^, ~}: different numbers" values))
        (first numbers)))))

(defparameter +methods+
  '(("CONNECT" nil nil "9.3.6") ("DELETE" nil t "9.3.5") ("GET" t t "9.3.1") ("HEAD" t t "9.3.2")
    ("OPTIONS" t t "9.3.7") ("POST" nil nil "9.3.3") ("PUT" nil t "9.3.4") ("TRACE" t t "9.3.8"))
  "RFC 9110's methods (its table in RFC 9110 §18.2): each (NAME SAFE
IDEMPOTENT SECTION), safe as RFC 9110 §9.2.1 means it, idempotent as
RFC 9110 §9.2.2 does. A method's name is case-sensitive (RFC 9110 §9.1).")

(defun method-safe-p (method)
  "METHOD is safe (RFC 9110 §9.2.1); one this layer does not know is not."
  (second (assoc method +methods+ :test #'string=)))

(defun method-idempotent-p (method)
  "METHOD is idempotent (RFC 9110 §9.2.2), so a client may send it again
when the connection fails before the response; one not known is not."
  (third (assoc method +methods+ :test #'string=)))

(defparameter +status-codes+
  '((100 "Continue") (101 "Switching Protocols") (200 "OK") (201 "Created") (202 "Accepted")
    (203 "Non-Authoritative Information") (204 "No Content") (205 "Reset Content") (206 "Partial Content")
    (300 "Multiple Choices") (301 "Moved Permanently") (302 "Found") (303 "See Other") (304 "Not Modified")
    (305 "Use Proxy") (306 "(Unused)") (307 "Temporary Redirect") (308 "Permanent Redirect")
    (400 "Bad Request") (401 "Unauthorized") (402 "Payment Required") (403 "Forbidden") (404 "Not Found")
    (405 "Method Not Allowed") (406 "Not Acceptable") (407 "Proxy Authentication Required")
    (408 "Request Timeout") (409 "Conflict") (410 "Gone") (411 "Length Required") (412 "Precondition Failed")
    (413 "Content Too Large") (414 "URI Too Long") (415 "Unsupported Media Type")
    (416 "Range Not Satisfiable") (417 "Expectation Failed") (418 "(Unused)") (421 "Misdirected Request")
    (422 "Unprocessable Content") (426 "Upgrade Required") (500 "Internal Server Error")
    (501 "Not Implemented") (502 "Bad Gateway") (503 "Service Unavailable") (504 "Gateway Timeout")
    (505 "HTTP Version Not Supported"))
  "RFC 9110's status codes and their descriptions, its table in
RFC 9110 §18.3.")

(defun status-reason (status)
  "STATUS's description in RFC 9110 §18.3, else its class's name; NIL for
what is not a status code."
  (or (second (assoc status +status-codes+))
      (let ((class (status-class status)))
        (and class (string-capitalize (substitute #\Space #\- (string class)))))))

(defun status-class (status)
  "STATUS's class by its first digit (RFC 9110 §15): :INFORMATIONAL,
:SUCCESSFUL, :REDIRECTION, :CLIENT-ERROR or :SERVER-ERROR; NIL when it is
not a status code (three digits, 100 to 599)."
  (and (integerp status) (<= 100 status 599)
       (svref #(:informational :successful :redirection :client-error :server-error)
              (1- (floor status 100)))))

(defun content-forbidden-p (method status)
  "A response of STATUS to a request of METHOD has no content
(RFC 9110 §6.4.1): one to HEAD (RFC 9110 §9.3.2), a 1xx, 204 or 304, and a
2xx to CONNECT (RFC 9110 §9.3.6)."
  (or (string= method "HEAD")
      (eq (status-class status) :informational)
      (member status '(204 304))
      (and (string= method "CONNECT") (eq (status-class status) :successful))))

(defun check-field-section (fields what)
  "Each of FIELDS (WHAT says which section) a field name and value as
RFC 9110 §5.1 and RFC 9110 §5.5 allow, else an HTTP-MESSAGE-ERROR."
  (loop for field in fields
        do (unless (and (consp field) (field-name-p (car field)))
             (malformed "~a: the field name ~s" what (if (consp field) (car field) field)))
           (unless (field-value-p (cdr field))
             (malformed "~a: the field ~a's value ~s" what (car field) (cdr field)))))

(defun check-request (request)
  "REQUEST as RFC 9110 allows it, else an HTTP-MESSAGE-ERROR: its method a
token (RFC 9110 §9.1); its target a path beginning with \"/\", or \"*\" for
OPTIONS, CONNECT apart (RFC 9110 §7.1, RFC 9110 §9.3.7); its fields and trailers well formed (RFC 9110 §5.1,
RFC 9110 §5.5); its content as long as a Content-Length says
(RFC 9110 §8.6). REQUEST is returned."
  (unless (token-p (request-method request))
    (malformed "the method ~s is not a token" (request-method request)))
  (let ((path (request-path request)))
    (unless (or (string= (request-method request) "CONNECT")
                (and (stringp path) (plusp (length path)) (char= (char path 0) #\/))
                (and (equal path "*") (string= (request-method request) "OPTIONS")))
      (malformed "the target ~s is not a path from \"/\" (nor \"*\" for OPTIONS)" path)))
  (check-field-section (request-fields request) "the header section")
  (check-field-section (request-trailers request) "the trailers")
  (let ((declared (content-length (request-fields request)))
        (length (length (request-content request))))
    (when (and declared (/= declared length))
      (malformed "Content-Length ~d, but the content is ~d octets" declared length)))
  request)

(defun check-response (response &optional (method "GET"))
  "RESPONSE, to a request of METHOD, as RFC 9110 allows it, else an
HTTP-MESSAGE-ERROR: its status a status code (RFC 9110 §15); its fields and
trailers well formed (RFC 9110 §5.1, RFC 9110 §5.5); its content none where
RFC 9110 §6.4.1 says so, else as long as a Content-Length says
(RFC 9110 §8.6). RESPONSE is returned."
  (unless (status-class (response-status response))
    (malformed "the status ~s is not a status code" (response-status response)))
  (check-field-section (response-fields response) "the header section")
  (check-field-section (response-trailers response) "the trailers")
  (let ((declared (content-length (response-fields response)))
        (length (length (response-content response))))
    (if (content-forbidden-p method (response-status response))
        (when (plusp length)
          (malformed "~d octets of content in a ~d to ~a" length (response-status response) method))
        (when (and declared (/= declared length))
          (malformed "Content-Length ~d, but the content is ~d octets" declared length))))
  response)

(defun answer (handler request)
  "HANDLER's response to REQUEST, as a server sends it: (values RESPONSE
FAILURE). A handler that fails, or returns what is not a well-formed
response, is answered for with 500 (RFC 9110 §15.6.1), FAILURE then the
condition. A response to HEAD, a 1xx, 204 or 304 goes without content, its
fields as they are (RFC 9110 §6.4.1, RFC 9110 §9.3.2: HEAD's Content-Length
is GET's)."
  (handler-case
      (let ((response (funcall handler request)))
        (unless (response-p response)
          (error "The handler answered ~s, not a response." response))
        (when (content-forbidden-p (request-method request) (response-status response))
          (setf response (%make-response :status (response-status response)
                                         :fields (response-fields response)
                                         :trailers (response-trailers response))))
        (values (check-response response (request-method request)) nil))
    (error (failure)
      (values (make-response :status 500 :fields '(("content-type" . "text/plain"))
                             :content "The server failed.")
              failure))))

(define-condition http-exchange-error (error)
  ((code :initarg :code :initform nil :reader http-exchange-error-code)
   (reason :initarg :reason :initform "" :reader http-exchange-error-reason))
  (:report (lambda (condition stream)
             (format stream "No response~@[ (~a)~]: ~a"
                     (http-exchange-error-code condition) (http-exchange-error-reason condition))))
  (:documentation "A request that got no whole response: the stream reset or the
connection gone. CODE is the version's error's name (\"REFUSED_STREAM\",
\"H3_REQUEST_REJECTED\"), or NIL."))

(defgeneric fetch (connection request &key timeout)
  (:documentation "REQUEST sent on CONNECTION, whichever version of HTTP it is
(each version's system defines a method for its connections), and its
response, whole, returned: a RESPONSE. A request that gets none signals
HTTP-EXCHANGE-ERROR; TIMEOUT is in seconds."))

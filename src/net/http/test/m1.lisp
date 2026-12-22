;;;; http/test/m1.lisp — M1: the semantics layer against RFC 9110's own
;;;; text, read from its semantic form (quic/specs/semantic/rfc9110.xml):
;;;; its method and status code tables, its token grammar; then the rules
;;;; it states in prose, each tested here: field values, combining field
;;;; lines, Content-Length, content a response may not have, and a server's
;;;; answer when its handler fails.

(in-package #:cl-selvedge-http-test)

(defun spec-list (expression)
  "EXPRESSION, an XPath, over RFC 9110's semantic form: its values, a list."
  (let ((value (xpath expression (semantic 9110))))
    (if (listp value) value (list value))))

(defun check-tables ()
  (check "RFC 9110 §18.2: the methods the source holds are the table's, each safe and idempotent as it says"
         (spec-list "for $r in //section[@number = '18.2']/table/row[cell[1] != '*']
                     return string-join($r/cell, ' ')")
         (loop for (name safe idempotent section) in +methods+
               collect (format nil "~a ~:[no~;yes~] ~:[no~;yes~] ~a" name safe idempotent section)))
  (check "RFC 9110 §18.3: the status codes the source holds are the table's, each with its description"
         (spec-list "for $r in //section[@number = '18.3']/table/row
                     return concat($r/cell[1], ' ', $r/cell[2])")
         (loop for (code description) in +status-codes+ collect (format nil "~d ~a" code description))))

(defun abnf-tchars ()
  "The octets RFC 9110 §5.6.2's tchar rule allows, read from its statement:
each quoted mark, and DIGIT and ALPHA as RFC 5234's core rules are."
  (let ((rule (selvedge-quic-test::statement 9110 "5.6.2" "tchar")))
    (sort (loop for alternative in (uiop:split-string (subseq rule 0 (position #\; rule)) :separator "/")
                for term = (string-trim " " alternative)
                append (cond ((string= term "DIGIT") (loop for c from 48 to 57 collect c))
                             ((string= term "ALPHA") (append (loop for c from 65 to 90 collect c)
                                                             (loop for c from 97 to 122 collect c)))
                             ((and (= (length term) 3) (char= (char term 0) #\"))
                              (list (char-code (char term 1))))
                             (t (error "tchar's term ~s is not read" term))))
          #'<)))

(defun refused (thunk)
  ":REFUSED when THUNK signals an HTTP-MESSAGE-ERROR, else what it returns."
  (handler-case (funcall thunk)
    (http-message-error () :refused)))

(defun check-fields ()
  (check "RFC 9110 §5.6.2: a token's characters are exactly those tchar allows, of all 256 octets"
         (abnf-tchars)
         (loop for c below 256 when (tchar-p (code-char c)) collect c))
  (check "RFC 9110 §5.1: a field name is a token, held in lower case; empty, a space, a colon (a pseudo-header's) or upper case refused"
         '(t nil nil nil nil)
         (mapcar (lambda (name) (and (field-name-p name) t)) '("x-my_field.1" "" "a b" ":path" "Host")))
  (check "RFC 9110 §5.5: a field value may hold spaces and tabs inside it, obs-text and nothing; never CR, LF or NUL, another control, or white space first or last"
         '(t t t t nil nil nil nil nil nil nil)
         (mapcar (lambda (value) (and (field-value-p value) t))
                 (list "text/html; q=0.9" (format nil "a~cb" #\Tab) (string (code-char 233)) ""
                       (format nil "a~cb" #\Return) (format nil "a~cb" #\Newline) (format nil "a~cb" (code-char 0))
                       (format nil "a~cb" (code-char 127)) " a" "a " (format nil "a~c" #\Tab))))
  (let ((fields '(("accept" . "text/html") ("x-a" . "1") ("Accept" . "text/plain") ("set-cookie" . "a=1")
                  ("set-cookie" . "b=2"))))
    (check "RFC 9110 §5.3: field lines of one name combined in order with comma and space, the name without case; Set-Cookie's not combined but listed"
           '("text/html, text/plain" "1" nil ("a=1" "b=2") :refused)
           (list (field-value fields "ACCEPT") (field-value fields "x-a") (field-value fields "x-b")
                 (field-values fields "set-cookie")
                 (handler-case (field-value fields "set-cookie") (error () :refused))))))

(defun check-content ()
  (check "RFC 9110 §8.6: Content-Length is digits, one number or a list of the same; different numbers, a sign, a space inside or nothing refused; none NIL"
         '(42 42 0 :refused :refused :refused :refused nil)
         (mapcar (lambda (values)
                   (refused (lambda () (content-length (mapcar (lambda (v) (cons "content-length" v)) values)))))
                 '(("42") ("42, 42") ("0") ("42, 43") ("-1") ("4 2") ("") ())))
  (check "RFC 9110 §6.4.1: no content in a response to HEAD, in a 1xx, 204 or 304, nor in a 2xx to CONNECT; content in GET's 200 and 404, and in CONNECT's 407"
         '(t t t t t nil nil nil)
         (mapcar (lambda (case) (and (apply #'content-forbidden-p case) t))
                 '(("HEAD" 200) ("GET" 103) ("GET" 204) ("GET" 304) ("CONNECT" 200)
                   ("GET" 200) ("GET" 404) ("CONNECT" 407))))
  (check "RFC 9110 §9.2.1, RFC 9110 §9.2.2: a method this layer does not know is neither safe nor idempotent; names case-sensitive"
         '(nil nil nil nil t t)
         (list (method-safe-p "PATCH") (method-idempotent-p "PATCH") (method-safe-p "get")
               (method-idempotent-p "post") (method-safe-p "GET") (method-idempotent-p "PUT")))
  (check "RFC 9110 §15: a status code's class by its first digit; 99 and 600 are none"
         '(:informational :successful :redirection :client-error :server-error nil nil "Not Found" "Successful")
         (list (status-class 100) (status-class 299) (status-class 308) (status-class 451) (status-class 599)
               (status-class 99) (status-class 600) (status-reason 404) (status-reason 299))))

(defun check-messages ()
  (flet ((request-refused (&rest arguments)
           (refused (lambda () (and (check-request (apply #'make-request arguments)) :taken)))))
    (check "RFC 9110 §9.1, RFC 9110 §5.5, RFC 9110 §8.6: a request taken whole; refused with a method not a token, a name in upper case, CR in a value or in a trailer's, content not as long as its Content-Length"
           '(:taken :refused :refused :refused :refused :refused)
           (list (request-refused :method "POST" :fields '(("content-length" . "5")) :content "hello")
                 (request-refused :method "GE T")
                 (request-refused :fields '(("Accept" . "*/*")))
                 (request-refused :fields (list (cons "x" (format nil "a~cb" #\Return))))
                 (request-refused :trailers (list (cons "x" (format nil "a~cb" #\Return))))
                 (request-refused :method "POST" :fields '(("content-length" . "4")) :content "hello")))
    (check "RFC 9110 §7.1, RFC 9110 §9.3.7: a target a path from \"/\", or \"*\" to OPTIONS, CONNECT apart; an empty one, a relative one, \"*\" to GET refused"
           '(:taken :taken :taken :refused :refused :refused)
           (list (request-refused :path "/a?b")
                 (request-refused :method "OPTIONS" :path "*")
                 (request-refused :method "CONNECT" :path nil :authority "example.org:443")
                 (request-refused :path "")
                 (request-refused :path "a")
                 (request-refused :path "*"))))
  (check "RFC 9110 §15, RFC 9110 §6.4.1: a response with a status not a status code refused, and one with content where none may be"
         '(:refused :refused :taken)
         (list (refused (lambda () (check-response (make-response :status 99))))
               (refused (lambda () (check-response (make-response :status 204 :content "x"))))
               (refused (lambda () (and (check-response (make-response :status 204)) :taken)))))
  (flet ((answered (method handler)
           (multiple-value-bind (response failure) (answer handler (make-request :method method))
             (list (response-status response) (content-text (response-content response))
                   (response-fields response) (and failure t)))))
    (let ((hello (lambda (request) (declare (ignore request))
                   (make-response :fields '(("content-length" . "5")) :content "hello"))))
      (check "RFC 9110 §9.3.2, RFC 9110 §15.6.1: the handler's answer to GET whole; to HEAD its fields without its content; a handler that fails, or answers what is not a response, 500"
             '((200 "hello" (("content-length" . "5")) nil)
               (200 "" (("content-length" . "5")) nil)
               (500 "The server failed." (("content-type" . "text/plain")) t)
               (500 "The server failed." (("content-type" . "text/plain")) t))
             (list (answered "GET" hello) (answered "HEAD" hello)
                   (answered "GET" (lambda (request) (declare (ignore request)) (error "no")))
                   (answered "GET" (lambda (request) (declare (ignore request)) "hello")))))))

(defun run-m1 ()
  "M1: the semantics layer. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-tables #'check-fields #'check-content #'check-messages
                      ;; every RFC section http/src cites leads to its text (Q1's check)
                      (lambda () (selvedge-quic-test::check-citations "cl-xml-vocabularies/net-http"))))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&M1: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))

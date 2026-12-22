;;;; http2/test/h7.lisp — H7: RFC 9218's priorities on HTTP/2. The
;;;; PRIORITY_UPDATE frame against its figure and SETTINGS_NO_RFC7540_PRIORITIES
;;;; against its registration, read from RFC 9218's semantic form; then a
;;;; server's connection whose window is used up, so that what it sends once
;;;; the window opens shows the order RFC 9218 §10 asks for: by urgency,
;;;; non-incremental streams one at a time, incremental ones in turn; the
;;;; Priority field, a PRIORITY_UPDATE before a stream opens and during its
;;;; response, and the response's own field (RFC 9218 §8) each moving it;
;;;; and the errors RFC 9218 §2.1 and RFC 9218 §7.1 name.

(in-package #:cl-selvedge-http2-test)

(defun priority-spec (expression)
  "EXPRESSION, an XPath, over RFC 9218's semantic form: its values, a list."
  (let ((value (xpath expression (semantic 9218))))
    (if (listp value) value (list value))))

(defun check-priority-frame ()
  (check "RFC 9218 §7.1: the PRIORITY_UPDATE layout is its figure, field for field"
         (priority-spec "let $s := //figure[@name = 'HTTP/2 PRIORITY_UPDATE Frame']
                         return for $f in $s/field
                         return concat($f/@name, ' (', $f/@width, ')', if ($f/@optional) then ' optional' else '',
                                       if ($f/@repeated) then ' repeated' else '', if ($f/@value) then concat(' = ', $f/@value) else '')")
         (mapcar #'layout-row (frame-layout :priority-update)))
  (check "RFC 9218 §16: SETTINGS_NO_RFC7540_PRIORITIES, its code and initial value, the registration's"
         (let ((all '()))
           (dolist (block (priority-spec "for $b in //section[@number = '16']//block return string($b)") (nreverse all))
             (cl-ppcre:register-groups-bind (code name initial)
                 ("Code: 0x([0-9a-fA-F]+) Name: (SETTINGS_[A-Z0-9_]+) Initial Value: (\\d+)" block)
               (push (list name (parse-integer code :radix 16) (parse-integer initial)) all))))
         +priority-settings+)
  (check "RFC 9218 §7.1: a PRIORITY_UPDATE written and read back; one on a stream other than 0 a connection PROTOCOL_ERROR"
         (list :priority-update 5 "u=2, i" '("PROTOCOL_ERROR" nil))
         (let ((frame (decode-http2-frame (encode-http2-frame :priority-update :prioritized-stream-id 5
                                                              :priority-field-value (map 'octets #'char-code "u=2, i")))))
           (list (second frame) (getf (cddr frame) :prioritized-stream-id)
                 (map 'string #'code-char (getf (cddr frame) :priority-field-value))
                 (frame-refusal (octets (selvedge-quic:integer-octets 5 3) #x10 0 (selvedge-quic:integer-octets 3 4)
                                        0 0 0 1 (char-code #\i)))))))

(defun priority-handler (request)
  "N octets of PATTERN-OCTETS for /bytes/N; the request's x-response-priority,
when it has one, the response's Priority field (RFC 9218 §8)."
  (let ((path (http:request-path request))
        (asked (http:field-value (http:request-fields request) "x-response-priority")))
    (http:make-response :fields (and asked (list (cons "priority" asked)))
                        :content (pattern-octets (parse-integer path :start 7)))))

(defun update-frame (id text)
  "A PRIORITY_UPDATE for stream ID, its Priority Field Value TEXT."
  (list :priority-update :prioritized-stream-id id :priority-field-value (map 'octets #'char-code text)))

(defun blocked (&rest sent)
  "A peer on a PRIORITY-HANDLER connection whose window stream 1's 65,535
octets have used up; then SENT, each a frame for EXCHANGE or a request
(ID FIELD VALUE ...), a GET ending its stream: their responses begun, their
content held until the window opens."
  (let ((peer (make-peer (make-server-connection 'priority-handler))))
    (exchange peer +client-preface+ '(:settings :setting ()))
    (flet ((request (id &rest fields)
             (list :headers :stream-identifier id :end_headers-flag 1 :end_stream-flag 1
                   :field-block-fragment (apply #'request-block peer fields))))
      (exchange peer (request 1 ":path" "/bytes/65535"))
      (dolist (item sent peer)
        (exchange peer (if (integerp (first item)) (apply #'request item) item))))))

(defun opened (peer &rest frames)
  "FRAMES sent, then the connection's window opened: the streams of the DATA
frames the server sends, in order, and each stream's content whole, by ID."
  (let* ((summary (apply #'exchange peer (append frames '((:window-update :stream-identifier 0 :window-size-increment 1000000)))))
         (data (remove :data summary :key #'first :test-not #'eq)))
    (values (mapcar #'second data)
            (loop for id in (sort (remove-duplicates (mapcar #'second data)) #'<)
                  collect (list id (length (apply #'octets (loop for d in data when (eql (second d) id) collect (third d))))
                                (fourth (find id data :key #'second :from-end t)))))))

(defun check-send-order ()
  (let ((each (lambda (ids) (mapcar (lambda (id) (list id 40000 t)) ids))))
    (check "RFC 9218 §10, RFC 9218 §4, RFC 9218 §5: DATA by the requests' Priority fields: urgency 1 first, then 3, then 5; at 3 the non-incremental stream whole, then the incremental two in turn; each response whole"
           (list '(7 7 7 5 5 5 9 11 9 11 9 11 3 3 3) (funcall each '(3 5 7 9 11)))
           (multiple-value-list
            (opened (blocked '(3 ":path" "/bytes/40000" "priority" "u=5")
                             '(5 ":path" "/bytes/40000")
                             '(7 ":path" "/bytes/40000" "priority" "u=1")
                             '(9 ":path" "/bytes/40000" "priority" "u=3, i")
                             '(11 ":path" "/bytes/40000" "priority" "i")))))
    (check "RFC 9218 §7, RFC 9218 §7.1, RFC 9218 §6: a PRIORITY_UPDATE for an idle stream held and taken over its Priority field when it opens; one for an open stream moving its response"
           (list '(13 13 13 3 3 3 5 5 5) (funcall each '(3 5 13)))
           (multiple-value-list
            (opened (blocked '(3 ":path" "/bytes/40000" "priority" "u=5")
                             '(5 ":path" "/bytes/40000")
                             (update-frame 13 "u=0")
                             '(13 ":path" "/bytes/40000" "priority" "u=7"))
                    (update-frame 3 "u=1"))))
    (check "RFC 9218 §8: the response's Priority field over the request's, a parameter it leaves out the request's"
           (list '(3 3 3 7 7 7 9 5 9 5 9 5) (funcall each '(3 5 7 9)))
           (multiple-value-list
            (opened (blocked '(3 ":path" "/bytes/40000" "priority" "u=5" "x-response-priority" "u=0")
                             '(5 ":path" "/bytes/40000" "priority" "u=1" "x-response-priority" "i")
                             '(7 ":path" "/bytes/40000" "priority" "u=1")
                             '(9 ":path" "/bytes/40000" "priority" "u=1" "x-response-priority" "i")))))))

(defun check-priority-errors ()
  (flet ((after (peer &rest frames) (goaway (apply #'exchange peer frames))))
    (check "RFC 9218 §7.1, RFC 9218 §7: a PRIORITY_UPDATE for stream 0, for a push stream, or whose value does not parse a PROTOCOL_ERROR; parameters unknown, out of range or of the wrong type ignored (RFC 9218 §4)"
           '("PROTOCOL_ERROR" "PROTOCOL_ERROR" "PROTOCOL_ERROR" nil (7 nil))
           (list (after (started) (update-frame 0 "u=1"))
                 (after (started) (update-frame 2 "u=1"))
                 (after (started) (update-frame 1 "u="))
                 (after (started) (update-frame 1 "u=9, i=4, x=?1"))
                 (let ((peer (started)))
                   (exchange peer (update-frame 1 "u=7, i=4, x=?1"))
                   (cdr (assoc 1 (selvedge-http2::http2-connection-updates (peer-connection peer)))))))
    (check "RFC 9218 §7.1: PRIORITY_UPDATEs for more idle streams than SETTINGS_MAX_CONCURRENT_STREAMS less those active a PROTOCOL_ERROR; the latest for a stream counted once (RFC 9218 §7)"
           '(nil "PROTOCOL_ERROR")
           (flet ((two () (started :settings '(("SETTINGS_MAX_CONCURRENT_STREAMS" . 2)))))
             (list (after (two) (update-frame 1 "u=1") (update-frame 3 "u=1") (update-frame 3 "u=2"))
                   (after (two) (update-frame 1 "u=1") (update-frame 3 "u=1") (update-frame 5 "u=1")))))
    (check "RFC 9218 §2.1: SETTINGS_NO_RFC7540_PRIORITIES other than 0 or 1 a PROTOCOL_ERROR, and so a change after the first; the same again none"
           '("PROTOCOL_ERROR" "PROTOCOL_ERROR" nil)
           (list (after (make-peer (make-server-connection 'echo-handler))
                        +client-preface+ '(:settings :setting ((:identifier 9 :value 2))))
                 (after (started :client-settings '((:identifier 9 :value 1)))
                        '(:settings :setting ((:identifier 9 :value 0))))
                 (after (started :client-settings '((:identifier 9 :value 1)))
                        '(:settings :setting ((:identifier 9 :value 1))))))))

(defun sent-frames (octets &key (start 0))
  "The frames in OCTETS from START, each (TYPE-NAME . FIELDS)."
  (loop with at = start
        for (frame next) = (multiple-value-list (decode-http2-frame octets :start at))
        while frame
        do (setf at next)
        collect (rest frame)))

(defun check-client-priorities ()
  (let* ((server (make-server-connection 'priority-handler))
         (client (make-http2-client))
         (preface (client-take-output client))
         (early (http2-reprioritize client 1 '(0 t))))
    (http2-receive server preface)
    (http2-client-receive client (take-output server))
    (let* ((id (http2-request client "GET" "/bytes/200000" "test" :fields '(("priority" . "u=6"))))
           (update (http2-reprioritize client id '(0 t)))
           (sent (client-take-output client))
           (frames (sent-frames sent)))
      (http2-receive server sent)
      (loop repeat 20
            do (http2-client-receive client (take-output server))
               (http2-receive server (client-take-output client)))
      (check "RFC 9218 §2.1, RFC 9218 §2.1.1, RFC 9218 §7.1: the client's first SETTINGS saying RFC 7540's priorities are not used; no PRIORITY_UPDATE before the server says the same, one on stream 0 after; the response whole"
             (list '((:identifier 2 :value 0) (:identifier 9 :value 1)) nil id '(0 "u=0, i") '(200 200000))
             (list (getf (cdr (first (sent-frames preface :start 24))) :setting)
                   early update
                   (let ((f (find :priority-update frames :key #'first)))
                     (list (getf (cdr f) :stream-identifier)
                           (map 'string #'code-char (getf (cdr f) :priority-field-value))))
                   (multiple-value-bind (status fields body) (http2-response client id)
                     (declare (ignore fields))
                     (list status (length body)))))))
  (let ((client (make-http2-client)))
    (client-take-output client)
    (http2-client-receive client (octets (encode-http2-frame :settings :setting '((:identifier 9 :value 2)))))
    (let ((settings (first (http2-client-goaway client))))
      (setf client (make-http2-client))
      (http2-client-receive client (octets (encode-http2-frame :settings :setting '())
                                           (encode-http2-frame :priority-update :prioritized-stream-id 1
                                                                                :priority-field-value (octets))))
      (check "RFC 9218 §2.1, RFC 9218 §7.1: a server's SETTINGS_NO_RFC7540_PRIORITIES of 2, or any PRIORITY_UPDATE from a server, a PROTOCOL_ERROR at the client"
             '("PROTOCOL_ERROR" "PROTOCOL_ERROR")
             (list settings (first (http2-client-goaway client)))))))

(defun run-h7 ()
  "H7: RFC 9218's priorities. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-priority-frame #'check-send-order #'check-priority-errors #'check-client-priorities))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&H7: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))

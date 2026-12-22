;;;; http2/test/h2.lisp — H2: HTTP/2's frames against RFC 9113's own text,
;;;; read from its semantic form (quic/specs/semantic/rfc9113.xml): each
;;;; frame's layout against its figure, field for field; the error codes,
;;;; settings and their initial values against RFC 9113 §7 and §6.5.2's
;;;; prose; the connection preface against RFC 9113 §3.4's figure; every
;;;; frame written and read back; and the refusals RFC 9113 §4.2 and §6
;;;; require of a frame before any connection sees it.

(in-package #:cl-selvedge-http2-test)

(defun http2-spec (expression)
  "EXPRESSION, an XPath, over RFC 9113's semantic form: its values, a list."
  (let ((value (xpath expression (semantic 9113))))
    (if (listp value) value (list value))))

(defun layout-row (field)
  "A layout's field as a figure's is read: name, width, optional, repeated,
fixed value."
  (format nil "~a (~a)~:[~; optional~]~:[~; repeated~]~@[ = ~a~]"
          (first field) (second field)
          (getf (cddr field) :when) (getf (cddr field) :count) (getf (cddr field) :value)))

(defun check-layouts ()
  "Each figure of RFC 9113 in RFC 9000's notation, and the layout its name
names (\"RST_STREAM Frame\" :RST-STREAM, \"HTTP Frame\" the header every
frame has); the SETTINGS figure's Setting against +SETTING+."
  (let ((rows "for $f in $s/field
               return concat($f/@name, ' (', $f/@width, ')', if ($f/@optional) then ' optional' else '',
                             if ($f/@repeated) then ' repeated' else '', if ($f/@value) then concat(' = ', $f/@value) else '')"))
    (dolist (name (http2-spec "for $f in //figure[@kind = 'struct'] return string($f/@name)"))
      (let ((type (if (string= name "HTTP Frame")
                      :frame-header
                      (intern (substitute #\- #\_ (string-upcase (subseq name 0 (search " Frame" name)))) :keyword))))
        (check (format nil "RFC 9113 §~a: the ~a layout is its figure, field for field"
                       (first (http2-spec (format nil "string(//figure[@name = ~a]/ancestor::section[1]/@number)"
                                                  (xpath-string name))))
                       name)
               (http2-spec (format nil "let $s := //figure[@name = ~a] return ~a" (xpath-string name) rows))
               (mapcar #'layout-row (frame-layout type)))))
    (check "RFC 9113 §6.5.1: a Setting is its figure"
           (http2-spec (format nil "let $s := //figure[@name = 'SETTINGS Frame']/struct[@name = 'Setting'] return ~a" rows))
           (mapcar #'layout-row +setting+))))

(defun check-codes ()
  (let ((errors (first (http2-spec "string-join(//section[@number = '7']/block, ' ')")))
        (settings (first (http2-spec "string-join(//section[@number = '6.5.2']/block, ' ')"))))
    (check "RFC 9113 §7: the error codes the source holds are the RFC's, each name and value"
           (let ((all '()))
             (cl-ppcre:do-register-groups (name code) ("([A-Z][A-Z0-9_]+) \\(0x([0-9a-f]+)\\):" errors)
               (push (cons name (parse-integer code :radix 16)) all))
             (nreverse all))
           +http2-errors+)
    (check "RFC 9113 §6.5.2: the settings the source holds are the RFC's, each name, identifier and initial value (2^16-1 read as the 65,535 the RFC gives beside it; none where it says unlimited or no limit)"
           (let ((starts '()))
             (cl-ppcre:do-scans (s e gs ge "SETTINGS_[A-Z_]+ \\(0x[0-9a-f]+\\):" settings)
               (declare (ignore e gs ge))
               (push s starts))
             (setf starts (nreverse starts))
             (loop for (start next) on starts
                   for chunk = (subseq settings start next)
                   collect (cl-ppcre:register-groups-bind (name code) ("^(SETTINGS_[A-Z_]+) \\(0x([0-9a-f]+)\\):" chunk)
                             (list name (parse-integer code :radix 16)
                                   (cl-ppcre:register-groups-bind (value)
                                       ("[Ii]nitial value(?: of [A-Z_]+)? is (?:2 ?\\^\\d+ ?(?:-1)? \\()?(\\d[\\d,]*)" chunk)
                                     (parse-integer (remove #\, value)))))))
           +settings+)
    (check "RFC 9113 §3.4: the client's connection preface is the RFC's figure"
           (selvedge-quic:hex-octets (subseq (string-trim '(#\Space #\Newline) (first (http2-spec "string(//section[@number = '3.4']/figure[1])"))) 2))
           +client-preface+)))

(defparameter +sample-frames+
  `((:data :stream-identifier 1 :end_stream-flag 1 :data ,(octets 1 2 3))
    (:data :stream-identifier 3 :padded-flag 1 :pad-length 4 :data ,(octets 9 9) :padding ,(octets 0 0 0 0))
    (:headers :stream-identifier 5 :end_headers-flag 1 :field-block-fragment ,(octets #x82 #x86 #x84))
    (:headers :stream-identifier 7 :priority-flag 1 :padded-flag 1 :pad-length 2 :exclusive 1
              :stream-dependency 5 :weight 200 :field-block-fragment ,(octets #x82) :padding ,(octets 0 0))
    (:priority :stream-identifier 9 :exclusive 0 :stream-dependency 7 :weight 15)
    (:rst-stream :stream-identifier 9 :error-code 8)
    (:settings :setting ((:identifier 1 :value 0) (:identifier 4 :value 1048576)))
    (:settings :ack-flag 1 :setting ())
    (:push-promise :stream-identifier 1 :end_headers-flag 1 :promised-stream-id 2
                   :field-block-fragment ,(octets #x82))
    (:ping :ack-flag 1 :opaque-data ,(octets 1 2 3 4 5 6 7 8))
    (:goaway :last-stream-id 9 :error-code 0 :additional-debug-data ,(octets 104 105))
    (:window-update :stream-identifier 0 :window-size-increment 65535)
    (:continuation :stream-identifier 7 :end_headers-flag 1 :field-block-fragment ,(octets #x84)))
  "A frame of each type, padded and prioritised where the type can be.")

(defun check-round-trips ()
  (check "RFC 9113 §4.1, RFC 9113 §6: a frame of each type written and read back, every field given read as given, its Length its payload's, and nothing left over"
         (mapcar (lambda (sample) (list (first sample) t t)) +sample-frames+)
         (mapcar (lambda (sample)
                   (let ((octets (apply #'encode-http2-frame sample)))
                     (multiple-value-bind (frame next) (decode-http2-frame octets)
                       (list (second frame)
                             (loop for (key value) on (rest sample) by #'cddr
                                   always (equalp (getf (cddr frame) key) value))
                             (and (= next (length octets)) (= (getf (cddr frame) :length) (- (length octets) 9)))))))
                 +sample-frames+))
  (let ((two (octets (encode-http2-frame :ping :opaque-data (octets 0 0 0 0 0 0 0 0))
                     (encode-http2-frame :window-update :stream-identifier 3 :window-size-increment 1))))
    (check "RFC 9113 §4.1: frames read one after another, a frame not yet whole is NIL, and a type not known is kept to be ignored (RFC 9113 §5.5)"
           (list :ping :window-update nil nil 77)
           (multiple-value-bind (first next) (decode-http2-frame two)
             (list (second first) (second (decode-http2-frame two :start next))
                   (decode-http2-frame two :start next :end (1- (length two)))
                   (second (decode-http2-frame (octets 0 0 1 77 0 0 0 0 0 9)))
                   (getf (cddr (decode-http2-frame (octets 0 0 1 77 0 0 0 0 0 9))) :type))))))

(defun frame-refusal (octets &rest keys)
  "The error reading OCTETS signals: (NAME STREAM), or :NONE."
  (handler-case (progn (apply #'decode-http2-frame octets keys) :none)
    (http2-error (e) (list (car (rassoc (http2-error-code e) +http2-errors+)) (http2-error-stream e)))))

(defun check-frame-refusals ()
  (flet ((frame (length type flags stream &rest payload)
           (octets (selvedge-quic:integer-octets length 3) type flags (selvedge-quic:integer-octets stream 4) payload)))
    (check "RFC 9113 §4.2: a frame over SETTINGS_MAX_FRAME_SIZE is a connection FRAME_SIZE_ERROR, at it none"
           (list '("FRAME_SIZE_ERROR" nil) :none)
           (list (frame-refusal (frame 16385 0 0 1) :max-frame-size 16384)
                 (frame-refusal (octets (frame 16384 0 0 1) (make-array 16384 :initial-element 0)))))
    (check "RFC 9113 §6.3, RFC 9113 §6.4, RFC 9113 §6.7, RFC 9113 §6.9: PRIORITY not 5 octets a stream FRAME_SIZE_ERROR; RST_STREAM not 4, PING not 8, WINDOW_UPDATE not 4 the connection's"
           (list '("FRAME_SIZE_ERROR" 1) '("FRAME_SIZE_ERROR" nil) '("FRAME_SIZE_ERROR" nil) '("FRAME_SIZE_ERROR" nil))
           (list (frame-refusal (frame 4 2 0 1 0 0 0 0))
                 (frame-refusal (frame 5 3 0 1 0 0 0 0 0))
                 (frame-refusal (frame 7 6 0 0 0 0 0 0 0 0 0))
                 (frame-refusal (frame 5 8 0 0 0 0 0 1 0))))
    (check "RFC 9113 §6.5: SETTINGS not a multiple of 6 octets, or an acknowledgment with any, a FRAME_SIZE_ERROR"
           (list '("FRAME_SIZE_ERROR" nil) '("FRAME_SIZE_ERROR" nil))
           (list (frame-refusal (frame 5 4 0 0 0 1 0 0 0))
                 (frame-refusal (frame 6 4 1 0 0 1 0 0 0 0))))
    (check "RFC 9113 §6.1, RFC 9113 §6.2, RFC 9113 §6.3, RFC 9113 §6.4, RFC 9113 §6.6, RFC 9113 §6.10: DATA, HEADERS, PRIORITY, RST_STREAM, PUSH_PROMISE, CONTINUATION on stream 0 a PROTOCOL_ERROR"
           (make-list 6 :initial-element '("PROTOCOL_ERROR" nil))
           (list (frame-refusal (frame 1 0 0 0 7))
                 (frame-refusal (frame 1 1 4 0 #x82))
                 (frame-refusal (frame 5 2 0 0 0 0 0 1 16))
                 (frame-refusal (frame 4 3 0 0 0 0 0 8))
                 (frame-refusal (frame 5 5 4 0 0 0 0 2 #x82))
                 (frame-refusal (frame 1 9 4 0 #x82))))
    (check "RFC 9113 §6.5, RFC 9113 §6.7, RFC 9113 §6.8: SETTINGS, PING, GOAWAY on a stream a PROTOCOL_ERROR"
           (make-list 3 :initial-element '("PROTOCOL_ERROR" nil))
           (list (frame-refusal (frame 0 4 0 1))
                 (frame-refusal (frame 8 6 0 1 0 0 0 0 0 0 0 0))
                 (frame-refusal (frame 8 7 0 1 0 0 0 0 0 0 0 0))))
    (check "RFC 9113 §6.1, RFC 9113 §6.2: padding as long as what is left of the payload or longer a PROTOCOL_ERROR; as long as all but the Pad Length, none (no data)"
           (list '("PROTOCOL_ERROR" nil) '("PROTOCOL_ERROR" nil) :none)
           (list (frame-refusal (frame 3 0 8 1 3 0 0))
                 (frame-refusal (frame 7 1 #x28 1 2 0 0 0 1 16 0))
                 (frame-refusal (frame 3 0 8 1 2 0 0))))
    (check "RFC 9113 §4.2: a frame too short for what its type must carry (a GOAWAY of 4 octets) a FRAME_SIZE_ERROR"
           '("FRAME_SIZE_ERROR" nil)
           (frame-refusal (frame 4 7 0 0 0 0 0 1)))))

(defun run-h2 ()
  "H2: frames. Return the number passed and the number failed."
  (setf *results* '())
  (dolist (part (list #'check-layouts #'check-codes #'check-round-trips #'check-frame-refusals))
    (handler-case (funcall part)
      (error (e) (push nil *results*) (format t "~&  x  ~a~%" e))))
  (let ((passed (count t *results*)) (failed (count nil *results*)))
    (format t "~&H2: ~d tests: ~d passed, ~d failed~%" (+ passed failed) passed failed)
    (values passed failed)))

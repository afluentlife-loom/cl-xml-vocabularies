;;;; http3/src/frames.lisp — HTTP/3's frames (RFC 9114 §7) and its stream
;;;; types (RFC 9114 §6.2), settings (RFC 9114 §7.2.4.1) and error codes
;;;; (RFC 9114 §8.1), with the PRIORITY_UPDATE frame of RFC 9218 §7.2. A
;;;; frame is its Type and Length, each a QUIC variable-length integer
;;;; (RFC 9000 §16), then its payload (RFC 9114 §7.1).

(in-package #:cl-selvedge-http3)

(defparameter +h3-frame-types+
  '((:data . #x00) (:headers . #x01) (:cancel-push . #x03) (:settings . #x04) (:push-promise . #x05)
    (:goaway . #x07) (:max-push-id . #x0d)
    (:priority-update . #xf0700) (:priority-update-push . #xf0701))
  "RFC 9114 §11.2.1: the frame types, by name; RFC 9218 §7.2: PRIORITY_UPDATE's
two, for a request stream and for a push.")

(defparameter +h3-reserved-frame-types+ '(#x02 #x06 #x08 #x09)
  "RFC 9114 §7.2.8: HTTP/2's frame types with no HTTP/3 frame (RFC 9114 §11.2.1:
PRIORITY, PING, WINDOW_UPDATE, CONTINUATION), never sent, and an error
received.")

(defparameter +h3-stream-types+
  '((:control . #x00) (:push . #x01) (:qpack-encoder . #x02) (:qpack-decoder . #x03))
  "RFC 9114 §11.2.4: the unidirectional stream types, the control stream's
and a push stream's; RFC 9204 §4.2: QPACK's encoder and decoder streams.")

(defparameter +h3-settings+
  '((:qpack-max-table-capacity . #x01) (:max-field-section-size . #x06) (:qpack-blocked-streams . #x07))
  "RFC 9114 §11.2.2: SETTINGS_MAX_FIELD_SECTION_SIZE; RFC 9204 §5: QPACK's
SETTINGS_QPACK_MAX_TABLE_CAPACITY and SETTINGS_QPACK_BLOCKED_STREAMS. Each
is 0 until the peer's SETTINGS says otherwise but MAX_FIELD_SECTION_SIZE,
which is unlimited (RFC 9114 §7.2.4.1).")

(defparameter +h3-reserved-settings+ '(#x00 #x02 #x03 #x04 #x05)
  "RFC 9114 §7.2.4.1: HTTP/2's settings with no HTTP/3 one (RFC 9114 §11.2.2),
never sent, and H3_SETTINGS_ERROR received.")

(defparameter +h3-errors+
  '(("H3_NO_ERROR" . #x100) ("H3_GENERAL_PROTOCOL_ERROR" . #x101) ("H3_INTERNAL_ERROR" . #x102)
    ("H3_STREAM_CREATION_ERROR" . #x103) ("H3_CLOSED_CRITICAL_STREAM" . #x104)
    ("H3_FRAME_UNEXPECTED" . #x105) ("H3_FRAME_ERROR" . #x106) ("H3_EXCESSIVE_LOAD" . #x107)
    ("H3_ID_ERROR" . #x108) ("H3_SETTINGS_ERROR" . #x109) ("H3_MISSING_SETTINGS" . #x10a)
    ("H3_REQUEST_REJECTED" . #x10b) ("H3_REQUEST_CANCELLED" . #x10c) ("H3_REQUEST_INCOMPLETE" . #x10d)
    ("H3_MESSAGE_ERROR" . #x10e) ("H3_CONNECT_ERROR" . #x10f) ("H3_VERSION_FALLBACK" . #x110))
  "RFC 9114 §8.1, RFC 9114 §11.2.3: the error codes, by name.")

(defun h3-code (name)
  "The error code NAME names (RFC 9114 §8.1), one of +H3-ERRORS+ or of
+QPACK-ERRORS+ (RFC 9204 §6)."
  (or (cdr (assoc name +h3-errors+ :test #'string=))
      (cdr (assoc name +qpack-errors+ :test #'string=))
      (error "~s is not an HTTP/3 or QPACK error." name)))

(define-condition h3-error (error)
  ((code :initarg :code :reader h3-error-code)
   (stream-id :initarg :stream-id :initform nil :reader h3-error-stream-id)
   (reason :initarg :reason :initform "" :reader h3-error-reason))
  (:report (lambda (condition stream)
             (format stream "HTTP/3: ~a (~:[a connection error~;~:*a stream error on ~d~] of type ~a)"
                     (h3-error-reason condition) (h3-error-stream-id condition) (h3-error-code condition))))
  (:documentation "An error of RFC 9114 §8: CODE names its type, one of +H3-ERRORS+;
a STREAM-ID makes it a stream error, which ends that stream only, else it is
a connection error, which closes the connection (RFC 9114 §8)."))

(defun h3-fail (code stream-id control &rest arguments)
  "Signal an H3-ERROR of type CODE, a stream error on STREAM-ID or (NIL) a
connection error, its reason CONTROL formatted with ARGUMENTS."
  (error 'h3-error :code code :stream-id stream-id :reason (apply #'format nil control arguments)))

(defun h3-grease-p (value)
  "Whether VALUE is 0x1f * N + 0x21, reserved to be ignored as a frame type
(RFC 9114 §7.2.8), a stream type (RFC 9114 §6.2.3), a setting
(RFC 9114 §7.2.4.1) or an error code (RFC 9114 §8.1)."
  (and (>= value #x21) (zerop (mod (- value #x21) #x1f))))

(defun varint-there (octets start)
  "The variable-length integer at START in OCTETS (RFC 9000 §16): (values
VALUE NEXT), or NIL while not all of it has come."
  (when (< start (length octets))
    (let ((length (ash 1 (ash (aref octets start) -6))))
      (when (<= (+ start length) (length octets))
        (q:decode-varint octets start)))))

(defun encode-h3-frame (type payload)
  "RFC 9114 §7.1: a frame of TYPE (a name of +H3-FRAME-TYPES+, or a code)
with PAYLOAD, its Type and Length variable-length integers."
  (let ((code (if (integerp type) type (cdr (assoc type +h3-frame-types+)))))
    (octets (q:encode-varint code) (q:encode-varint (length payload)) payload)))

(defun read-h3-frame (octets start)
  "The frame at START in OCTETS (RFC 9114 §7.1): (values TYPE PAYLOAD NEXT),
TYPE its code, NEXT the index after it; NIL while not all of it has come."
  (multiple-value-bind (type at) (varint-there octets start)
    (when type
      (multiple-value-bind (length at) (varint-there octets at)
        (when (and length (<= (+ at length) (length octets)))
          (values type (subseq octets at (+ at length)) (+ at length)))))))

(defun payload-integers (payload count what)
  "The COUNT variable-length integers that are all of PAYLOAD, a WHAT frame's,
in a list; RFC 9114 §7.1: a payload with more or fewer is H3_FRAME_ERROR."
  (let ((at 0) (values '()))
    (dotimes (i count)
      (multiple-value-bind (value next) (varint-there payload at)
        (unless value
          (h3-fail "H3_FRAME_ERROR" nil "~a's payload ends before its fields (RFC 9114 §7.1)" what))
        (push value values)
        (setf at next)))
    (unless (= at (length payload))
      (h3-fail "H3_FRAME_ERROR" nil "~a's payload has ~d octets past its fields (RFC 9114 §7.1)"
               what (- (length payload) at)))
    (nreverse values)))

(defun encode-settings (settings)
  "RFC 9114 §7.2.4: a SETTINGS frame's payload, SETTINGS each (NAME . VALUE),
NAME of +H3-SETTINGS+ or a code: its identifier and value, two
variable-length integers."
  (apply #'octets
         (loop for (name . value) in settings
               collect (q:encode-varint (if (integerp name) name (cdr (assoc name +h3-settings+))))
               collect (q:encode-varint value))))

(defun decode-settings (payload)
  "RFC 9114 §7.2.4: a SETTINGS frame's PAYLOAD, as ((CODE . VALUE) ...): an
identifier twice H3_SETTINGS_ERROR (which RFC 9114 §7.2.4 lets a receiver
make it), one of HTTP/2's reserved ones too (RFC 9114 §7.2.4.1), a pair cut
short H3_FRAME_ERROR (RFC 9114 §7.1). An identifier not known is kept, for
the caller to ignore (RFC 9114 §7.2.4)."
  (let ((at 0) (settings '()))
    (loop while (< at (length payload))
          do (multiple-value-bind (id next) (varint-there payload at)
               (multiple-value-bind (value next) (and id (varint-there payload next))
                 (unless value
                   (h3-fail "H3_FRAME_ERROR" nil "a SETTINGS pair cut short (RFC 9114 §7.1)"))
                 (when (member id +h3-reserved-settings+)
                   (h3-fail "H3_SETTINGS_ERROR" nil "the setting 0x~x is HTTP/2's, reserved (RFC 9114 §7.2.4.1)" id))
                 (when (assoc id settings)
                   (h3-fail "H3_SETTINGS_ERROR" nil "the setting 0x~x twice (RFC 9114 §7.2.4)" id))
                 (push (cons id value) settings)
                 (setf at next))))
    (nreverse settings)))

(defun setting (settings name)
  "The value of the setting NAME (of +H3-SETTINGS+) in SETTINGS, as
DECODE-SETTINGS gives them; its initial value when they leave it out, 0, or
NIL for an unlimited MAX_FIELD_SECTION_SIZE (RFC 9114 §7.2.4.1,
RFC 9204 §5)."
  (let ((pair (assoc (cdr (assoc name +h3-settings+)) settings)))
    (cond (pair (cdr pair))
          ((eq name :max-field-section-size) nil)
          (t 0))))

(defun decode-priority-update (payload)
  "RFC 9218 §7.2: a PRIORITY_UPDATE's PAYLOAD, (values ID FIELD-VALUE): the
Prioritized Element ID, a variable-length integer, then the Priority Field
Value, ASCII to the payload's end; its ID cut short H3_FRAME_ERROR
(RFC 9114 §7.1)."
  (multiple-value-bind (id at) (varint-there payload 0)
    (unless id
      (h3-fail "H3_FRAME_ERROR" nil "a PRIORITY_UPDATE without its element's ID (RFC 9218 §7.2)"))
    (values id (map 'string #'code-char (subseq payload at)))))

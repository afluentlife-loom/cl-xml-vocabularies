;;;; http2/src/frames.lisp — HTTP/2's frames (RFC 9113 §4, RFC 9113 §6),
;;;; declared as the RFC draws them in RFC 9000's notation (RFC 9000 §1.3,
;;;; as RFC 9113 §2.2 adopts it) and read and written by selvedge-quic's
;;;; interpreter of it (quic/src/layout.lisp); the error codes (RFC 9113 §7)
;;;; and settings (RFC 9113 §6.5.2); and the size and stream rules a frame
;;;; is held to before any connection sees it.

(in-package #:cl-selvedge-http2)

(defparameter +http2-errors+
  '(("NO_ERROR" . #x00) ("PROTOCOL_ERROR" . #x01) ("INTERNAL_ERROR" . #x02)
    ("FLOW_CONTROL_ERROR" . #x03) ("SETTINGS_TIMEOUT" . #x04) ("STREAM_CLOSED" . #x05)
    ("FRAME_SIZE_ERROR" . #x06) ("REFUSED_STREAM" . #x07) ("CANCEL" . #x08)
    ("COMPRESSION_ERROR" . #x09) ("CONNECT_ERROR" . #x0a) ("ENHANCE_YOUR_CALM" . #x0b)
    ("INADEQUATE_SECURITY" . #x0c) ("HTTP_1_1_REQUIRED" . #x0d))
  "RFC 9113 §7: each error code's name and value.")

(defparameter +settings+
  '(("SETTINGS_HEADER_TABLE_SIZE" #x01 4096)
    ("SETTINGS_ENABLE_PUSH" #x02 1)
    ("SETTINGS_MAX_CONCURRENT_STREAMS" #x03 nil)
    ("SETTINGS_INITIAL_WINDOW_SIZE" #x04 65535)
    ("SETTINGS_MAX_FRAME_SIZE" #x05 16384)
    ("SETTINGS_MAX_HEADER_LIST_SIZE" #x06 nil))
  "RFC 9113 §6.5.2: each setting's name, identifier and initial value (NIL:
unlimited).")

(defparameter +priority-settings+
  '(("SETTINGS_NO_RFC7540_PRIORITIES" #x09 0))
  "RFC 9218 §2.1: the setting that says RFC 7540's priority signals are not
used, 0 or 1, initially 0; RFC 9218 §16 registers its code.")

(defun setting-entry (name)
  "NAME's (IDENTIFIER INITIAL), RFC 9113 §6.5.2's or RFC 9218 §2.1's."
  (or (rest (assoc name (append +settings+ +priority-settings+) :test #'string=))
      (error "No HTTP/2 setting ~s." name)))

(define-condition http2-error (error)
  ((code :initarg :code :reader http2-error-code)
   (stream :initarg :stream :initform nil :reader http2-error-stream)
   (reason :initarg :reason :reader http2-error-reason))
  (:report (lambda (condition stream)
             (format stream "HTTP/2 ~:[connection~;stream~] error ~a~@[ on stream ~d~]: ~a"
                     (http2-error-stream condition)
                     (car (rassoc (http2-error-code condition) +http2-errors+))
                     (http2-error-stream condition)
                     (http2-error-reason condition))))
  (:documentation "RFC 9113 §5.4: a connection error (STREAM NIL), answered
with GOAWAY and the connection closed (RFC 9113 §5.4.1), or a stream
error, answered with RST_STREAM on that stream (RFC 9113 §5.4.2)."))

(defun http2-fail (name stream control &rest arguments)
  "Signal error NAME (RFC 9113 §7), on STREAM, or the connection's when NIL."
  (error 'http2-error :code (or (cdr (assoc name +http2-errors+ :test #'string=))
                                (error "No HTTP/2 error ~a." name))
                      :stream stream
                      :reason (apply #'format nil control arguments)))

(defun flag (name)
  "A :WHEN predicate: the flag NAME (\"PADDED Flag\") is set."
  (let ((key (selvedge-quic::field-key name)))
    (lambda (fields context) (declare (ignore context)) (eql (getf fields key) 1))))

(defun less-padding (fields left context)
  "A :LENGTH: what is left of the frame but its padding (RFC 9113 §6.1).
Padding as long as the payload or longer is a PROTOCOL_ERROR."
  (declare (ignore context))
  (let ((pad (or (getf fields :pad-length) 0)))
    (when (> pad left)
      (http2-fail "PROTOCOL_ERROR" nil "~d octets of padding in ~d left of the frame" pad left))
    (- left pad)))

(defun padding-length (fields left context)
  (declare (ignore left context))
  (or (getf fields :pad-length) 0))

(defparameter +setting+
  '(("Identifier" "16")
    ("Value" "32"))
  "RFC 9113 §6.5.1: a Setting.")

(defparameter +http2-frame-layouts+
  `((:frame-header ("Length" "24") ("Type" "8") ("Flags" "8") ("Reserved" "1") ("Stream Identifier" "31")
                   ("Frame Payload" ".." :length "Length"))
    (:data ("Length" "24") ("Type" "8" :value "0x00")
           ("Unused Flags" "4") ("PADDED Flag" "1") ("Unused Flags" "2") ("END_STREAM Flag" "1")
           ("Reserved" "1") ("Stream Identifier" "31")
           ("Pad Length" "8" :when ,(flag "PADDED Flag"))
           ("Data" ".." :length less-padding)
           ("Padding" "..2040" :length padding-length))
    (:headers ("Length" "24") ("Type" "8" :value "0x01")
              ("Unused Flags" "2") ("PRIORITY Flag" "1") ("Unused Flag" "1") ("PADDED Flag" "1")
              ("END_HEADERS Flag" "1") ("Unused Flag" "1") ("END_STREAM Flag" "1")
              ("Reserved" "1") ("Stream Identifier" "31")
              ("Pad Length" "8" :when ,(flag "PADDED Flag"))
              ("Exclusive" "1" :when ,(flag "PRIORITY Flag"))
              ("Stream Dependency" "31" :when ,(flag "PRIORITY Flag"))
              ("Weight" "8" :when ,(flag "PRIORITY Flag"))
              ("Field Block Fragment" ".." :length less-padding)
              ("Padding" "..2040" :length padding-length))
    (:priority ("Length" "24" :value "0x05") ("Type" "8" :value "0x02") ("Unused Flags" "8")
               ("Reserved" "1") ("Stream Identifier" "31")
               ("Exclusive" "1") ("Stream Dependency" "31") ("Weight" "8"))
    (:rst-stream ("Length" "24" :value "0x04") ("Type" "8" :value "0x03") ("Unused Flags" "8")
                 ("Reserved" "1") ("Stream Identifier" "31")
                 ("Error Code" "32"))
    (:settings ("Length" "24") ("Type" "8" :value "0x04") ("Unused Flags" "7") ("ACK Flag" "1")
               ("Reserved" "1") ("Stream Identifier" "31" :value "0")
               ("Setting" "48" :count t :layout +setting+))
    (:push-promise ("Length" "24") ("Type" "8" :value "0x05")
                   ("Unused Flags" "4") ("PADDED Flag" "1") ("END_HEADERS Flag" "1") ("Unused Flags" "2")
                   ("Reserved" "1") ("Stream Identifier" "31")
                   ("Pad Length" "8" :when ,(flag "PADDED Flag"))
                   ("Reserved" "1") ("Promised Stream ID" "31")
                   ("Field Block Fragment" ".." :length less-padding)
                   ("Padding" "..2040" :length padding-length))
    (:ping ("Length" "24" :value "0x08") ("Type" "8" :value "0x06") ("Unused Flags" "7") ("ACK Flag" "1")
           ("Reserved" "1") ("Stream Identifier" "31" :value "0")
           ("Opaque Data" "64"))
    (:goaway ("Length" "24") ("Type" "8" :value "0x07") ("Unused Flags" "8")
             ("Reserved" "1") ("Stream Identifier" "31" :value "0")
             ("Reserved" "1") ("Last-Stream-ID" "31") ("Error Code" "32")
             ("Additional Debug Data" ".."))
    (:window-update ("Length" "24" :value "0x04") ("Type" "8" :value "0x08") ("Unused Flags" "8")
                    ("Reserved" "1") ("Stream Identifier" "31")
                    ("Reserved" "1") ("Window Size Increment" "31"))
    (:continuation ("Length" "24") ("Type" "8" :value "0x09")
                   ("Unused Flags" "5") ("END_HEADERS Flag" "1") ("Unused Flags" "2")
                   ("Reserved" "1") ("Stream Identifier" "31")
                   ("Field Block Fragment" ".."))
    (:priority-update ("Length" "24") ("Type" "8" :value "0x10") ("Unused Flags" "8")
                      ("Reserved" "1") ("Stream Identifier" "31")
                      ("Reserved" "1") ("Prioritized Stream ID" "31")
                      ("Priority Field Value" "..")))
  "RFC 9113 §4.1 (the header every frame has) and RFC 9113 §6.1-6.10, each
frame as its figure draws it, field for field (test/h2.lisp holds each
against its figure): the RFC's [brackets] a :WHEN on the flag that brings
the field, padding's and a fragment's lengths from the Pad Length. Then
RFC 9218 §7.1's PRIORITY_UPDATE, as its figure draws it.")

(defun frame-layout (type)
  (or (cdr (assoc type +http2-frame-layouts+)) (error "No HTTP/2 frame ~s." type)))

(defun frame-type-code (type)
  "TYPE's code, the value its figure fixes its Type to (RFC 9113 §6)."
  (selvedge-quic::parse-fixed-value
   (selvedge-quic::field-option (find "Type" (frame-layout type) :key #'first :test #'string=) :value)))

(defun frame-type (code)
  "The frame CODE is the Type of, or NIL for a type this endpoint does not
know, which RFC 9113 §4.1 and RFC 9113 §5.5 say to ignore."
  (loop for (type) in (rest +http2-frame-layouts+)
        when (eql (frame-type-code type) code) return type))

(defun check-frame-header (type length flags stream)
  "RFC 9113 §6's rules a frame's header alone settles: the stream it may or
must not be on (a PROTOCOL_ERROR), the length its type fixes or allows (a
FRAME_SIZE_ERROR; a PRIORITY frame's only its stream's, RFC 9113 §6.3)."
  (case type
    ((:data :headers :priority :rst-stream :push-promise :continuation)
     (when (zerop stream)
       (http2-fail "PROTOCOL_ERROR" nil "a ~a frame on stream 0" type)))
    ;; RFC 9218 §7.1: PRIORITY_UPDATE on stream 0 alone
    ((:settings :ping :goaway :priority-update)
     (unless (zerop stream)
       (http2-fail "PROTOCOL_ERROR" nil "a ~a frame on stream ~d" type stream))))
  (case type
    (:priority (unless (= length 5)
                 (http2-fail "FRAME_SIZE_ERROR" stream "a PRIORITY frame of ~d octets, not 5" length)))
    (:rst-stream (unless (= length 4)
                   (http2-fail "FRAME_SIZE_ERROR" nil "an RST_STREAM frame of ~d octets, not 4" length)))
    (:ping (unless (= length 8)
             (http2-fail "FRAME_SIZE_ERROR" nil "a PING frame of ~d octets, not 8" length)))
    (:window-update (unless (= length 4)
                      (http2-fail "FRAME_SIZE_ERROR" nil "a WINDOW_UPDATE frame of ~d octets, not 4" length)))
    (:settings (cond ((and (logtest flags 1) (plusp length))
                      (http2-fail "FRAME_SIZE_ERROR" nil "a SETTINGS acknowledgment of ~d octets" length))
                     ((plusp (mod length 6))
                      (http2-fail "FRAME_SIZE_ERROR" nil "a SETTINGS frame of ~d octets, not a multiple of 6" length))))))

(defun decode-http2-frame (octets &key (start 0) (end (length octets)) (max-frame-size 16384))
  "The frame in OCTETS at START: (values FRAME NEXT), FRAME (:FRAME TYPE .
FIELDS) as its layout reads, or (:FRAME NIL :TYPE CODE ...) for a type not
known; NIL when the octets to END do not yet hold a whole frame. A frame
longer than MAX-FRAME-SIZE (SETTINGS_MAX_FRAME_SIZE) is a FRAME_SIZE_ERROR
(RFC 9113 §4.2), as is one too short for what its type must carry; a
header breaking RFC 9113 §6's rules is CHECK-FRAME-HEADER's error."
  (when (< (- end start) 9)
    (return-from decode-http2-frame nil))
  (let* ((length (selvedge-quic:octets-integer octets :start start :end (+ start 3)))
         (code (aref octets (+ start 3)))
         (flags (aref octets (+ start 4)))
         (stream (logand (selvedge-quic:octets-integer octets :start (+ start 5) :end (+ start 9)) #x7fffffff))
         (next (+ start 9 length))
         (type (frame-type code)))
    (when (> length max-frame-size)
      (http2-fail "FRAME_SIZE_ERROR" nil "a frame of ~d octets, over the ~d allowed" length max-frame-size))
    (when (> next end)
      (return-from decode-http2-frame nil))
    (if (null type)
        (values (list :frame nil :type code :flags flags :stream-identifier stream
                      :frame-payload (subseq octets (+ start 9) next))
                next)
        (progn
          (check-frame-header type length flags stream)
          (values (list* :frame type
                         (handler-case (selvedge-quic:decode-layout (frame-layout type) octets :start start :end next)
                           (selvedge-quic:quic-error (e)
                             (http2-fail "FRAME_SIZE_ERROR" nil "a ~a frame of ~d octets: ~a"
                                         type length (selvedge-quic:quic-error-reason e)))))
                  next)))))

(defun encode-http2-frame (type &rest fields)
  "The octets of a TYPE frame of FIELDS (a plist, keyed as DECODE-HTTP2-FRAME
reads): every flag, unused and reserved bit 0 and padding none unless
given, and the Length (RFC 9113 §4.1) its payload's."
  (let* ((layout (frame-layout type))
         (defaults (loop for (name) in layout
                         for key = (selvedge-quic::field-key name)
                         when (or (search "Flag" name) (string= name "Reserved"))
                           append (list key 0)
                         when (string= name "Padding")
                           append (list key (octets))
                         when (string= name "Stream Identifier")
                           append (list key 0)))
         (given (append fields (list :length 0) defaults))
         (out (selvedge-quic:encode-layout layout given)))
    (unless (getf fields :length)
      (replace out (selvedge-quic:integer-octets (- (length out) 9) 3)))
    out))

(defparameter +client-preface+
  (selvedge-quic:hex-octets "505249202a20485454502f322e300d0a0d0a534d0d0a0d0a")
  "RFC 9113 §3.4: the octets a client's connection begins with, \"PRI *
HTTP/2.0\\r\\n\\r\\nSM\\r\\n\\r\\n\", before its SETTINGS frame.")

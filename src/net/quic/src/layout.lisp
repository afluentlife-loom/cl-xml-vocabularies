;;;; quic/src/layout.lisp — RFC 9000 §1.3's notation, interpreted: the
;;;; packets and frames are declared as the RFC draws them, and one reader
;;;; and one writer serve them all.
;;;;
;;;; A layout is a list of fields, each (NAME WIDTH . OPTIONS), NAME and
;;;; WIDTH exactly as the RFC's figure writes them ("ACK Delay" "i"), so a
;;;; test can hold each layout against its figure (test/q2.lisp). WIDTH is
;;;;   i        a variable-length integer (§16)
;;;;   N        N bits: an integer below 64 bits (a first byte's fields are
;;;;            read bit by bit), else N/8 octets
;;;;   A..B     octets, at least A and at most B bits (either may be
;;;;            missing: "..", "8..", "..128"), their number given by
;;;;            :LENGTH, else the rest of what holds them
;;; OPTIONS:
;;;   :VALUE   the value the RFC fixes ("1", "0x02..0x03"), checked on
;;;            reading, written when none is given
;;;   :WHEN    present only when this predicate of the fields read so far
;;;            (a plist) holds: the RFC's [brackets]
;;;   :COUNT   repeated as many times as the named field says, or, given T,
;;;            to the end: the RFC's "..."
;;;   :LENGTH  the named field giving the octets' number, or a function of
;;;            the fields read so far and the octets left
;;;   :LAYOUT  each occurrence is itself a layout (an ACK Range, a Frame)
;;;   :INTEGER a range of octets read as a big-endian integer (a Packet
;;;            Number)
;;; A value read is kept under the keyword of its name ("ACK Delay" is
;;; :ACK-DELAY); a field another names as its :LENGTH or :COUNT is computed
;;; when writing if it is not given.

(in-package #:cl-selvedge-quic)

;;; ── Errors ──────────────────────────────────────────────────────────

(define-condition quic-error (error)
  ((code :initarg :code :reader quic-error-code)
   (frame-type :initarg :frame-type :initform nil :reader quic-error-frame-type)
   (reason :initarg :reason :initform "" :reader quic-error-reason))
  (:report (lambda (condition stream)
             (format stream "QUIC ~a~@[ (frame type 0x~2,'0x)~]: ~a"
                     (or (transport-error-name (quic-error-code condition)) (quic-error-code condition))
                     (quic-error-frame-type condition) (quic-error-reason condition))))
  (:documentation "A connection error (RFC 9000 §11.1): its transport error
CODE (§20.1), and the frame type that caused it, if one did."))

(defparameter +transport-errors+
  '((#x00 "NO_ERROR") (#x01 "INTERNAL_ERROR") (#x02 "CONNECTION_REFUSED")
    (#x03 "FLOW_CONTROL_ERROR") (#x04 "STREAM_LIMIT_ERROR") (#x05 "STREAM_STATE_ERROR")
    (#x06 "FINAL_SIZE_ERROR") (#x07 "FRAME_ENCODING_ERROR") (#x08 "TRANSPORT_PARAMETER_ERROR")
    (#x09 "CONNECTION_ID_LIMIT_ERROR") (#x0a "PROTOCOL_VIOLATION") (#x0b "INVALID_TOKEN")
    (#x0c "APPLICATION_ERROR") (#x0d "CRYPTO_BUFFER_EXCEEDED") (#x0e "KEY_UPDATE_ERROR")
    (#x0f "AEAD_LIMIT_REACHED") (#x10 "NO_VIABLE_PATH") ((#x0100 . #x01ff) "CRYPTO_ERROR"))
  "The transport error codes, RFC 9000 §20.1 (its Table 7 registers them):
each its value, or the range of values a TLS alert maps to, and its name.")

(defun transport-error-code (name)
  (let ((entry (find name +transport-errors+ :key #'second :test #'string=)))
    (unless entry (error "No transport error ~s." name))
    (let ((value (first entry))) (if (consp value) (car value) value))))

(defun transport-error-name (code)
  (second (find-if (lambda (value) (if (consp value) (<= (car value) code (cdr value)) (eql value code)))
                   +transport-errors+ :key #'first)))

(defun quic-error (name format &rest arguments)
  (error 'quic-error :code (transport-error-code name) :reason (apply #'format nil format arguments)))

;;; ── Widths and values ───────────────────────────────────────────────

(defun field-key (name)
  "\"ACK Delay\" is :ACK-DELAY."
  (intern (string-upcase (substitute #\- #\Space name)) :keyword))

(defun width-kind (width)
  "(values KIND A B) for WIDTH: :VARINT; :BITS and the number; or :RANGE and
its bounds in bits, either NIL when missing."
  (let ((dots (search ".." width)))
    (cond ((string= width "i") (values :varint))
          ((null dots) (values :bits (parse-integer width)))
          (t (values :range
                     (and (plusp dots) (parse-integer width :end dots))
                     (and (< (+ dots 2) (length width)) (parse-integer width :start (+ dots 2))))))))

(defun parse-fixed-value (text)
  "An RFC's fixed value: \"1\" is 1, \"0x1c..0x1d\" is (#x1c . #x1d)."
  (flet ((number (s) (if (and (> (length s) 2) (string-equal "0x" s :end2 2))
                         (parse-integer s :start 2 :radix 16)
                         (parse-integer s))))
    (let ((dots (search ".." text)))
      (if dots
          (cons (number (subseq text 0 dots)) (number (subseq text (+ dots 2))))
          (number text)))))

(defun value-fits-p (value fixed)
  (if (consp fixed) (and (integerp value) (<= (car fixed) value (cdr fixed))) (eql value fixed)))

(defun field-name (field) (first field))
(defun field-width (field) (second field))
(defun field-option (field option) (getf (cddr field) option))

;;; ── Reading ─────────────────────────────────────────────────────────

(defun decode-layout (layout octets &key (start 0) (end (length octets)) context)
  "Read LAYOUT from OCTETS between START and END: (values FIELDS NEXT), FIELDS
a plist of each field read, NEXT the index after the last. A layout that
ends off an octet boundary, a field running past END, a fixed value not
met, or octets outside a width's bounds is FRAME_ENCODING_ERROR (RFC 9000
§12.4). CONTEXT is handed to :WHEN and :LENGTH functions."
  (let ((bit (* 8 start)) (fields '()))
    (labels ((fail (format &rest arguments)
               (error 'quic-error :code (transport-error-code "FRAME_ENCODING_ERROR")
                                  :reason (apply #'format nil format arguments)))
             (octet-aligned (name)
               (unless (zerop (mod bit 8)) (fail "~a is not on an octet boundary" name))
               (floor bit 8))
             (lookup (name) (getf fields (field-key name)))
             (read-bits (n name)
               (when (> (+ bit n) (* 8 end)) (fail "~a runs past the end" name))
               (let ((value 0))
                 (dotimes (i n)
                   (multiple-value-bind (byte offset) (floor (+ bit i) 8)
                     (setf value (logior (ash value 1) (ldb (byte 1 (- 7 offset)) (aref octets byte))))))
                 (incf bit n)
                 value))
             (read-octets (count name)
               (let ((at (octet-aligned name)))
                 (when (> (+ at count) end) (fail "~a runs past the end" name))
                 (incf bit (* 8 count))
                 (subseq octets at (+ at count))))
             (read-one (field)
               (let ((name (field-name field)) (width (field-width field)) (sub (field-option field :layout)))
                 (multiple-value-bind (kind a b) (width-kind width)
                   (cond (sub
                          (let ((at (octet-aligned name)))
                            (multiple-value-bind (value next)
                                (decode-layout (symbol-value sub) octets :start at :end end :context context)
                              (setf bit (* 8 next))
                              value)))
                         ((eq kind :varint)
                          (let ((at (octet-aligned name)))
                            (when (>= at end) (fail "~a runs past the end" name))
                            (when (> (+ at (ash 1 (ldb (byte 2 6) (aref octets at)))) end)
                              (fail "~a runs past the end" name))
                            (multiple-value-bind (value next) (decode-varint octets at)
                              (setf bit (* 8 next))
                              value)))
                         ((eq kind :bits)
                          (if (< a 64) (read-bits a name) (read-octets (floor a 8) name)))
                         (t
                          (let* ((left (- end (octet-aligned name)))
                                 (length-option (field-option field :length))
                                 (count (cond ((stringp length-option) (lookup length-option))
                                              (length-option (funcall length-option fields left context))
                                              (t left))))
                            (when (or (and a (< (* 8 count) a)) (and b (> (* 8 count) b)))
                              (fail "~a is ~d octets, outside ~a bits" name count width))
                            (let ((value (read-octets count name)))
                              (if (field-option field :integer) (octets-integer value) value)))))))))
      (dolist (field layout)
        (let ((when (field-option field :when)))
          (when (or (null when) (funcall when fields context))
            (let* ((count (field-option field :count))
                   (value (cond ((eq count t)
                                 (loop while (< bit (* 8 end)) collect (read-one field)))
                                (count
                                 (loop repeat (lookup count) collect (read-one field)))
                                (t (read-one field))))
                   (fixed (field-option field :value)))
              (when (and fixed (not (value-fits-p value (parse-fixed-value fixed))))
                (fail "~a is ~a, not ~a" (field-name field) value fixed))
              (setf fields (append fields (list (field-key (field-name field)) value)))))))
      (values fields (octet-aligned "the end")))))

;;; ── Writing ─────────────────────────────────────────────────────────

(defun encode-layout (layout fields &key context)
  "The octets FIELDS (a plist, as DECODE-LAYOUT reads) make in LAYOUT. A
field another field names as its :LENGTH or :COUNT is computed when FIELDS
does not give it, as is a field whose value the RFC fixes to one value."
  (let ((out (make-array 16 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (bit 0) (written '()))
    (labels ((value-of (field)
               (let ((key (field-key (field-name field))))
                 (multiple-value-bind (value present) (fieldp key)
                   (cond (present value)
                         ((derived field))
                         ((field-option field :value)
                          (let ((fixed (parse-fixed-value (field-option field :value))))
                            (if (consp fixed) (error "~a needs a value in ~a." (field-name field) (field-option field :value)) fixed)))
                         (t (error "No value for ~a." (field-name field)))))))
             (fieldp (key)
               (let ((tail (member key fields)))
                 (values (second tail) (and tail t))))
             (derived (field)
               ;; the length or count of the field that names this one
               (let ((name (field-name field)))
                 (dolist (other layout nil)
                   (let ((value (getf fields (field-key (field-name other)))))
                     (cond ((equal (field-option other :length) name)
                            (return (length value)))
                           ((equal (field-option other :count) name)
                            (return (length value))))))))
             (put-bits (value n)
               (dotimes (i n)
                 (multiple-value-bind (byte offset) (floor bit 8)
                   (when (= byte (length out)) (vector-push-extend 0 out))
                   (setf (ldb (byte 1 (- 7 offset)) (aref out byte)) (ldb (byte 1 (- n 1 i)) value)))
                 (incf bit)))
             (put-octets (octets)
               (unless (zerop (mod bit 8)) (error "Octets off an octet boundary."))
               (loop for o across octets do (vector-push-extend o out))
               (incf bit (* 8 (length octets))))
             (write-one (field value)
               (let ((sub (field-option field :layout)))
                 (multiple-value-bind (kind a) (width-kind (field-width field))
                   (cond (sub (put-octets (encode-layout (symbol-value sub) value :context context)))
                         ((eq kind :varint) (put-octets (encode-varint value)))
                         ((eq kind :bits) (if (< a 64) (put-bits value a) (put-octets value)))
                         ((field-option field :integer)
                          (let ((length-option (field-option field :length)))
                            (put-octets (integer-octets value (if (stringp length-option)
                                                                   (getf written (field-key length-option))
                                                                   (funcall length-option written nil context))))))
                         (t (put-octets value)))))))
      (dolist (field layout)
        (let ((when (field-option field :when)))
          (when (or (null when) (funcall when written context))
            (let ((value (value-of field)))
              (if (field-option field :count)
                  (dolist (each value) (write-one field each))
                  (write-one field value))
              (setf written (append written (list (field-key (field-name field)) value)))))))
      (unless (zerop (mod bit 8)) (error "The layout ends off an octet boundary."))
      (coerce out '(simple-array (unsigned-byte 8) (*))))))

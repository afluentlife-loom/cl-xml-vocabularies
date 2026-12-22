;;;; quic/src/varint.lisp — RFC 9000 §16, Variable-Length Integer Encoding.
;;;;
;;;; The two most significant bits of the first byte give the encoding's
;;;; length, 1, 2, 4 or 8 bytes, for 6-, 14-, 30- or 62-bit values; the value
;;;; is the remaining bits in network byte order (§16, Table 4). A value need
;;;; not be encoded in the fewest bytes, save a frame's type (§12.4); this
;;;; encodes in the fewest. Appendix A.1 gives the decoding and its examples,
;;;; which test/q1.lisp reads from the RFC.

(in-package #:cl-selvedge-quic)

(defconstant +varint-maximum+ (1- (expt 2 62))
  "The largest value a variable-length integer holds (§16).")

(defun varint-length (value)
  "How many bytes the shortest encoding of VALUE takes."
  (cond ((< value (expt 2 6)) 1)
        ((< value (expt 2 14)) 2)
        ((< value (expt 2 30)) 4)
        ((<= value +varint-maximum+) 8)
        (t (error "~d is more than a variable-length integer holds (RFC 9000 §16)." value))))

(defun encode-varint (value &optional (length (varint-length value)))
  "VALUE as a variable-length integer of LENGTH bytes, the shortest by
default; the length's prefix in its top two bits."
  (let ((out (integer-octets value length)))
    (setf (aref out 0) (logior (aref out 0)
                               (ash (ecase length (1 0) (2 1) (4 2) (8 3)) 6)))
    out))

(defun decode-varint (octets &optional (start 0))
  "The variable-length integer at START in OCTETS: (values VALUE NEXT), NEXT
the index after it (§A.1)."
  (let* ((first (aref octets start))
         (length (ash 1 (ash first -6))))
    (values (logior (ash (logand first #x3f) (* 8 (1- length)))
                    (octets-integer octets :start (1+ start) :end (+ start length)))
            (+ start length))))

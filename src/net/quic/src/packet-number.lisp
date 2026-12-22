;;;; quic/src/packet-number.lisp — RFC 9000 §17.1, Packet Number Encoding
;;;; and Decoding.
;;;;
;;;; A packet carries only the least significant 1 to 4 bytes of its packet
;;;; number; the receiver recovers the rest as the value nearest the next it
;;;; expects. The sender uses enough bytes for more than twice the range from
;;;; the largest acknowledged packet number (§17.1), as Appendix A.2's
;;;; algorithm does; the receiver decodes as Appendix A.3's does.

(in-package #:cl-selvedge-quic)

(defun packet-number-length (full-pn largest-acked)
  "How many bytes to send FULL-PN in, LARGEST-ACKED the largest packet number
the peer has acknowledged in its space, or NIL for none (§A.2)."
  (let* ((unacked (if largest-acked (- full-pn largest-acked) (1+ full-pn)))
         ;; at least one bit more than the base-2 logarithm of the range
         (bits (1+ (integer-length unacked))))
    (max 1 (ceiling bits 8))))

(defun decode-packet-number (largest-pn truncated-pn pn-bits)
  "The packet number TRUNCATED-PN (its PN-BITS least significant bits) stands
for, LARGEST-PN the largest packet number received in its space so far, or
NIL for none (§A.3): the candidate nearest the next expected."
  (let* ((expected (if largest-pn (1+ largest-pn) 0))
         (window (ash 1 pn-bits))
         (half (ash window -1))
         (mask (1- window))
         (candidate (logior (logand expected (lognot mask)) truncated-pn)))
    (cond ((and (<= candidate (- expected half))
                (< candidate (- (expt 2 62) window)))
           (+ candidate window))
          ((and (> candidate (+ expected half))
                (>= candidate window))
           (- candidate window))
          (t candidate))))

;;;; quic/src/octets.lisp — byte vectors, the currency of everything here.

(in-package #:cl-selvedge-quic)

(deftype octets (&optional (length '*)) `(simple-array (unsigned-byte 8) (,length)))

(defun make-octets (length &optional (initial 0))
  (make-array length :element-type '(unsigned-byte 8) :initial-element initial))

(defun octets (&rest parts)
  "One octet vector of PARTS in order: octet vectors, octets, or lists of
octets."
  (let* ((total (loop for p in parts sum (if (integerp p) 1 (length p))))
         (out (make-octets total))
         (at 0))
    (dolist (p parts out)
      (if (integerp p)
          (progn (setf (aref out at) p) (incf at))
          (progn (replace out p :start1 at) (incf at (length p)))))))

(defun hex-octets (hex)
  "The octets HEX spells, whitespace and colons ignored."
  (let ((digits (remove-if (lambda (c) (or (member c '(#\Space #\Tab #\Newline #\Return #\:)))) hex)))
    (let ((out (make-octets (floor (length digits) 2))))
      (dotimes (i (length out) out)
        (setf (aref out i) (parse-integer digits :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16))))))

(defun octets-hex (octets)
  (format nil "~(~{~2,'0x~}~)" (coerce octets 'list)))

(defun integer-octets (value length)
  "VALUE as LENGTH octets, most significant first (network byte order)."
  (let ((out (make-octets length)))
    (dotimes (i length out)
      (setf (aref out (- length i 1)) (ldb (byte 8 (* 8 i)) value)))))

(defun octets-integer (octets &key (start 0) (end (length octets)))
  "The integer OCTETS from START to END spell, most significant first."
  (loop with value = 0
        for i from start below end
        do (setf value (logior (ash value 8) (aref octets i)))
        finally (return value)))

(defun xor-octets (a b)
  "A with B exclusive-ored into it, octet by octet, as a new vector."
  (let ((out (copy-seq a)))
    (dotimes (i (min (length a) (length b)) out)
      (setf (aref out i) (logxor (aref a i) (aref b i))))))

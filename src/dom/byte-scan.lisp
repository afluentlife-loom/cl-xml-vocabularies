;;;; byte-scan.lisp — finding the next interesting octet several at a time.
;;;;
;;;; WHY. The scaffold scanner reads UTF-8 octets (SCAFFOLD-PARSE converts
;;;; every input before SCAFFOLD-SCAN), and two of its loops spend most of
;;;; their bytes looking at octets that need nothing: the door's ASCII run
;;;; (%REQUIRE-UTF8-CHARS) and the character-data loop, which on a
;;;; text-heavy document stops only at `<', `&', `]', CR and the illegal
;;;; controls. Measured 2026-10-10 (narrative scaffold-simd): that loop was
;;;; 11% of a parse of the XSLT 3.0 Recommendation's source, ~2 ns an
;;;; octet, the door another 2%.
;;;;
;;;; WHAT. An OCTET SET — any set of ASCII octets — and the first index in
;;;; [START, END) holding one of its members (%FIND-IN-OCTET-SET); and the
;;;; first index holding an octet >= #x80 (%FIND-NON-ASCII). With sb-simd
;;;; on arm64 both look at sixteen octets a step: the set's membership is
;;;; two 16-entry tables indexed by an octet's low and high nibble, whose
;;;; AND is non-zero exactly for members (each high nibble 0-7 owns one bit;
;;;; the low-nibble table holds, for each low nibble, the bits of the high
;;;; nibbles it completes into a member) — two TBL lookups and an AND, one
;;;; test for any lane. Exact for every ASCII set; an octet >= #x80 has a
;;;; high nibble with no bit and is never a member. Without sb-simd, one
;;;; table lookup an octet.
;;;;
;;;; OPTIONAL, as heddle does it (heddle src/simd.lisp, read not imported):
;;;; sb-simd is an SBCL contrib not every SBCL has — the MacPorts SBCL 2.6.8
;;;; on the x86-64 Intel Mac machine answers "Don't know how to REQUIRE SB-SIMD". So
;;;; the REQUIRE is tried, and :CL-XML-VOCABULARIES-SIMD pushed only when
;;;; it loads, on arm64 only (the x86 TBL is SSSE3's PSHUFB, which no x86
;;;; machine here has loaded to check); every form below naming sb-simd is
;;;; read only under that feature, and without it each scan is the loop.
;;;;
;;;; WHY A FILE OF ITS OWN. Each machine's code sits behind a reader
;;;; conditional, and a form for another machine reads as nothing on this
;;;; one, so the structure editors cannot place it from here.

(in-package #:cl-xml-vocabularies/dom)

(eval-when (:compile-toplevel :load-toplevel :execute)
  #+arm64
  (when (ignore-errors (require :sb-simd) t)
    (pushnew :cl-xml-vocabularies-simd *features*)))

;;; An octet set: 256 membership octets (0 or 1, the scalar loop's table),
;;; then the 16-octet low-nibble table and the 16-octet high-nibble table
;;; the NEON loop loads.
(deftype octet-set () '(simple-array (unsigned-byte 8) (288)))

(defun make-octet-set (member-p)
  "The octet set of every ASCII octet B for which (MEMBER-P B) is true.
   MEMBER-P is asked about #x00-#x7F only: an octet >= #x80 is never a
   member, which is what lets sixteen nibble-table entries hold the set."
  (let ((set (make-array 288 :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for b from 0 below 128
          when (funcall member-p b)
            do (setf (aref set b) 1
                     (aref set (+ 256 (logand b 15)))
                     (logior (aref set (+ 256 (logand b 15))) (ash 1 (ash b -4)))))
    (loop for h from 0 below 8 do (setf (aref set (+ 272 h)) (ash 1 h)))
    set))

#+(and cl-xml-vocabularies-simd arm64)
(defun %find-in-octet-set-neon (set bytes start end)
  "%FIND-IN-OCTET-SET with NEON, sixteen octets a step. END is within
   BYTES (the caller checks), so the loads read unchecked."
  (declare (type octet-set set) (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum start end)
           (optimize speed (safety 0)))
  (let ((lo (sb-simd-neon:u8.16-aref set 256))
        (hi (sb-simd-neon:u8.16-aref set 272))
        (nibble (sb-simd-neon:u8.16 15))
        (i start))
    (declare (type fixnum i))
    (loop while (<= (+ i 16) end)
          do (let ((v (sb-simd-neon:u8.16-aref bytes i)))
               (when (plusp (sb-simd-neon:u8.16-horizontal-max
                             (sb-simd-neon:u8.16-and
                              (sb-simd-neon:u8.16-shuffle lo (sb-simd-neon:u8.16-and v nibble))
                              (sb-simd-neon:u8.16-shuffle hi (sb-simd-neon:u8.16-shiftr v 4)))))
                 (return)))
             (incf i 16))
    ;; the member, in the block a step found it in, or the last few octets
    (%find-in-octet-set-loop set bytes i end)))

(defun %find-in-octet-set-loop (set bytes start end)
  "%FIND-IN-OCTET-SET an octet at a time: the scan without sb-simd, and
   the oracle the NEON scan is checked against."
  (declare (type octet-set set) (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum start end)
           (optimize speed))
  (loop for k of-type fixnum from start below end
        when (/= 0 (aref set (aref bytes k))) return k
        finally (return end)))

(defun %find-in-octet-set (set bytes start end)
  "The first index in [START, END) of BYTES whose octet is in SET (an
   OCTET-SET, MAKE-OCTET-SET), or END when there is none."
  (declare (type octet-set set) (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum start end)
           (optimize speed))
  #+(and cl-xml-vocabularies-simd arm64)
  (when (<= end (length bytes))
    (return-from %find-in-octet-set (%find-in-octet-set-neon set bytes start end)))
  (%find-in-octet-set-loop set bytes start end))

#+(and cl-xml-vocabularies-simd arm64)
(defun %find-non-ascii-neon (bytes start end)
  "%FIND-NON-ASCII with NEON: sixty-four octets a step (four registers
   OR-ed, one test of the high bit), then sixteen, then one. END is within
   BYTES (the caller checks), so the loads read unchecked."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum start end) (optimize speed (safety 0)))
  (let ((i start))
    (declare (type fixnum i))
    (flet ((at (k) (sb-simd-neon:u8.16-aref bytes k)))
      (declare (inline at))
      (loop while (<= (+ i 64) end)
            do (when (>= (sb-simd-neon:u8.16-horizontal-max
                          (sb-simd-neon:u8.16-or
                           (sb-simd-neon:u8.16-or (at i) (at (+ i 16)))
                           (sb-simd-neon:u8.16-or (at (+ i 32)) (at (+ i 48)))))
                         #x80)
                 (return))
               (incf i 64))
      (loop while (<= (+ i 16) end)
            do (when (>= (sb-simd-neon:u8.16-horizontal-max (at i)) #x80)
                 (return))
               (incf i 16)))
    ;; the octet, in the block a step found it in, or the last few octets
    (%find-non-ascii-loop bytes i end)))

(defun %find-non-ascii-loop (bytes start end)
  "%FIND-NON-ASCII an octet at a time: the scan without sb-simd, and the
   oracle the NEON scan is checked against."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum start end) (optimize speed))
  (loop for k of-type fixnum from start below end
        when (>= (aref bytes k) #x80) return k
        finally (return end)))

(defun %find-non-ascii (bytes start end)
  "The first index in [START, END) of BYTES whose octet is #x80 or above,
   or END when every octet there is ASCII."
  (declare (type (simple-array (unsigned-byte 8) (*)) bytes) (type fixnum start end) (optimize speed))
  #+(and cl-xml-vocabularies-simd arm64)
  (when (<= end (length bytes))
    (return-from %find-non-ascii (%find-non-ascii-neon bytes start end)))
  (%find-non-ascii-loop bytes start end))

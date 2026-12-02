;;;; blake3-reference.lisp — BLAKE3, the reference implementation (Cloud2 B3,
;;;; 2026-10-19).
;;;;
;;;; THE PAPER'S ONE-SHOT DESCRIPTION, written apart from blake3.lisp so that
;;;; each checks the other: it shares nothing with the production code but
;;;; the constants the paper fixes, CL-XML-VOCABULARIES/BLAKE3:+IV+ and
;;;; +MSG-PERMUTATION+. The document followed is the one blake3.lisp's header
;;;; names (blake3.pdf, BLAKE3-specs ac78a717). Clarity over speed: the whole
;;;; input is split into chunks up front, the tree is built recursively by
;;;; BLAKE3 section 2.5's rule for its shape, and every intermediate is a fresh vector.
;;;;
;;;; READ BY fn:hash's *SAFETY* 3 cross-check (fn40-hash.lisp) and by the
;;;; oracle suites in test/xqueryx-tests.lisp; never on fn:hash's own path.

(defpackage #:cl-xml-vocabularies/blake3-reference
  (:use #:cl)
  (:import-from #:cl-xml-vocabularies/blake3 #:+iv+ #:+msg-permutation+)
  (:export #:reference-blake3))

(in-package #:cl-xml-vocabularies/blake3-reference)

(defun add32 (&rest xs) (logand #xFFFFFFFF (reduce #'+ xs)))

(defun rotr (x n) (logand #xFFFFFFFF (logior (ash x (- n)) (ash x (- 32 n)))))

(defun g (v a b c d mx my)
  "BLAKE3 section 2.2, the quarter-round G_i(a, b, c, d)."
  (setf (aref v a) (add32 (aref v a) (aref v b) mx)
        (aref v d) (rotr (logxor (aref v d) (aref v a)) 16)
        (aref v c) (add32 (aref v c) (aref v d))
        (aref v b) (rotr (logxor (aref v b) (aref v c)) 12)
        (aref v a) (add32 (aref v a) (aref v b) my)
        (aref v d) (rotr (logxor (aref v d) (aref v a)) 8)
        (aref v c) (add32 (aref v c) (aref v d))
        (aref v b) (rotr (logxor (aref v b) (aref v c)) 7)))

(defun round-function (v m)
  "BLAKE3 section 2.2: G over the four columns, then the four diagonals."
  (g v 0 4 8 12 (aref m 0) (aref m 1))
  (g v 1 5 9 13 (aref m 2) (aref m 3))
  (g v 2 6 10 14 (aref m 4) (aref m 5))
  (g v 3 7 11 15 (aref m 6) (aref m 7))
  (g v 0 5 10 15 (aref m 8) (aref m 9))
  (g v 1 6 11 12 (aref m 10) (aref m 11))
  (g v 2 7 8 13 (aref m 12) (aref m 13))
  (g v 3 4 9 14 (aref m 14) (aref m 15)))

(defun permute (m)
  "BLAKE3 section 2.2: the message words for the next round, by Table 2."
  (map 'vector (lambda (i) (aref m i)) +msg-permutation+))

(defun compress (h m tee b d)
  "BLAKE3 section 2.2, the compression function: chaining value H (8 words), message block
   M (16 words), counter TEE, block length B, flags D — 16 output words."
  (let ((v (concatenate 'vector h (subseq +iv+ 0 4)
                        (list (logand tee #xFFFFFFFF) (ash tee -32) b d))))
    (dotimes (r 7)
      (round-function v m)
      (when (< r 6) (setf m (permute m))))
    (dotimes (i 8)
      (setf (aref v i) (logxor (aref v i) (aref v (+ i 8)))
            (aref v (+ i 8)) (logxor (aref v (+ i 8)) (aref h i))))
    v))

(defun words (octets)
  "OCTETS (a multiple of 4 long) as little-endian 32-bit words."
  (coerce (loop for i from 0 below (length octets) by 4
                collect (loop for k below 4 sum (ash (aref octets (+ i k)) (* 8 k))))
          'vector))

(defun block-words (octets)
  "A block of up to 64 OCTETS, zero-padded to 64 (BLAKE3 section 2.1), as 16 words."
  (let ((padded (make-array 64 :initial-element 0)))
    (replace padded octets)
    (words padded)))

(defun split (octets size)
  "OCTETS in pieces of SIZE, the last possibly shorter — and one empty piece
   for empty input (BLAKE3 section 2.1: `the input is split into contiguous chunks', of
   which the last may be short or, for an empty input, empty)."
  (if (zerop (length octets))
      (list (vector))
      (loop for i from 0 below (length octets) by size
            collect (subseq octets i (min (length octets) (+ i size))))))

;;; A node's OUTPUT is what the root step needs to finalize it: the
;;; arguments of its last compression, the ROOT flag not yet set (BLAKE3 section 2.6).
(defstruct node-output cv block counter len flags)

(defun chaining-value (o)
  (subseq (compress (node-output-cv o) (node-output-block o) (node-output-counter o)
                    (node-output-len o) (node-output-flags o))
          0 8))

(defun chunk-output (key chunk counter flags)
  "BLAKE3 section 2.4: the chunk's blocks compressed in turn, the first with CHUNK_START,
   the last with CHUNK_END, each into the next one's chaining value."
  (let* ((blocks (split chunk 64))
         (cv key))
    (loop for (blk . more) on blocks
          for first = t then nil
          for d = (logior flags (if first 1 0) (if more 0 2))
          do (if more
                 (setf cv (subseq (compress cv (block-words blk) counter 64 d) 0 8))
                 (return (make-node-output :cv cv :block (block-words blk) :counter counter
                                           :len (length blk) :flags d))))))

(defun subtree-output (key chunks first-counter flags)
  "BLAKE3 section 2.5: `the left subtree contains the largest power of 2 number of chunks
   that leaves at least one chunk for the right subtree'; a parent's block is
   its children's chaining values, its counter 0, its length 64, and it
   carries the PARENT flag."
  (let ((n (length chunks)))
    (if (= n 1)
        (chunk-output key (first chunks) first-counter flags)
        (let ((left (ash 1 (1- (integer-length (1- n))))))
          (make-node-output
           :cv key
           :block (concatenate 'vector
                               (chaining-value (subtree-output key (subseq chunks 0 left)
                                                               first-counter flags))
                               (chaining-value (subtree-output key (subseq chunks left)
                                                               (+ first-counter left) flags)))
           :counter 0 :len 64 :flags (logior flags 4))))))

(defun root-octets (o length)
  "BLAKE3 section 2.6: the root node compressed with the ROOT flag and output counters 0,
   1, 2 …, all 16 words of each, little-endian, the first LENGTH octets."
  (let ((out (make-array length :element-type '(unsigned-byte 8))))
    (loop for blk from 0 below (ceiling length 64)
          for words = (compress (node-output-cv o) (node-output-block o) blk
                                (node-output-len o) (logior (node-output-flags o) 8))
          do (loop for i from (* 64 blk) below (min length (* 64 (1+ blk)))
                   do (setf (aref out i)
                            (ldb (byte 8 (* 8 (mod i 4))) (aref words (floor (mod i 64) 4))))))
    out))

(defun hash-with (key flags octets length)
  (root-octets (subtree-output key (split octets 1024) 0 flags) length))

(defun reference-blake3 (octets &key key derive-key-context (length 32))
  "BLAKE3 of OCTETS, the first LENGTH octets, by the paper's one-shot
   description (BLAKE3 section 2.3's three modes: hash; keyed_hash with a 32-octet KEY and
   flag 16; derive_key with DERIVE-KEY-CONTEXT, whose hash under flag 32 is
   the key for the material under flag 64)."
  (let ((octets (coerce octets 'vector)))
    (cond (key (hash-with (words (coerce key 'vector)) 16 octets length))
          (derive-key-context
           (hash-with (words (hash-with (coerce +iv+ 'vector) 32
                                        (coerce (babel:string-to-octets derive-key-context
                                                                        :encoding :utf-8)
                                                'vector)
                                        32))
                      64 octets length))
          (t (hash-with (coerce +iv+ 'vector) 0 octets length)))))

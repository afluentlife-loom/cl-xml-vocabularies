;;;; blake3.lisp — BLAKE3, the production implementation (Cloud2 B3, 2026-10-19).
;;;;
;;;; WHAT DEFINES IT. spec:fn-40#func-hash “fn:hash”: `BLAKE3: the BLAKE3 algorithm
;;;; defined by [BLAKE3 Hashing]', whose entry in the draft's non-normative
;;;; bibliography reads `Blake3 Algorithm Specification. Available at:
;;;; https://github.com/BLAKE3-team/BLAKE3-specs/blob/master/blake3.pdf'
;;;; (specs/functions-and-operators-40.xml, the Editor's Draft of 15
;;;; September 2026, read through tools/spec-queries.lisp). That URL names a
;;;; branch, not a revision. This file follows the document it resolves to:
;;;; Jack O'Connor, Jean-Philippe Aumasson, Samuel Neves, Zooko
;;;; Wilcox-O'Hearn, "BLAKE3: one function, fast everywhere", blake3.pdf at
;;;; BLAKE3-specs ac78a717 (2021-11-02, the last change to the PDF), whose
;;;; changes since its publication at ae25a921 (2020-01-09) are editorial:
;;;; no constant, flag, round or tree rule moved.
;;;;
;;;; WHY IN THE REPOSITORY. David, 2026-10-19: implement it here, with an
;;;; oracle or two for the tests and a cross-check when safety is at its
;;;; highest; no hash library. Ironclad, which supplies fn:hash's other
;;;; digests, has no BLAKE3.
;;;;
;;;; TWO IMPLEMENTATIONS. This one is chunked and incremental: a HASHER holds
;;;; every buffer it needs (the chunk being compressed, the stack of subtree
;;;; chaining values, the compression scratch), so feeding it octets
;;;; allocates nothing. blake3-reference.lisp is the paper's one-shot
;;;; description, written separately; the two share only +IV+ and
;;;; +MSG-PERMUTATION+, below. test/xqueryx-tests.lisp drives both through the
;;;; BLAKE3 team's official test vectors (the :blake3 corpus) and against each
;;;; other.

(defpackage #:cl-xml-vocabularies/blake3
  (:use #:cl)
  (:export #:+iv+ #:+msg-permutation+
           #:hasher #:make-hasher #:hasher-update #:hasher-finalize #:blake3
           #:+chunk-start+ #:+chunk-end+ #:+parent+ #:+root+ #:+keyed-hash+
           #:+derive-key-context+ #:+derive-key-material+))

(in-package #:cl-xml-vocabularies/blake3)

;;; ------------------------------------------------------------------
;;; The constants the paper fixes — the two the reference shares
;;; ------------------------------------------------------------------

(deftype u32 () '(unsigned-byte 32))
(deftype u32-vector (n) `(simple-array (unsigned-byte 32) (,n)))
(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defparameter +iv+
  (make-array 8 :element-type '(unsigned-byte 32)
                :initial-contents '(#x6A09E667 #xBB67AE85 #x3C6EF372 #xA54FF53A
                                    #x510E527F #x9B05688C #x1F83D9AB #x5BE0CD19))
  "BLAKE3 specification, section 2.2, Table 1: `Constants IV_0 … IV_7 used in the initialization of
   BLAKE3' — SHA-256's.")

(defparameter +msg-permutation+
  (make-array 16 :element-type '(unsigned-byte 8)
                 :initial-contents '(2 6 3 10 7 0 4 13 1 11 12 5 9 14 15 8))
  "BLAKE3 specification, section 2.2, Table 2: the permutation applied to the message words after
   each round of the compression function.")

;;; BLAKE3 section 2.1, Table 3: the domain-separation flags.
(defconstant +chunk-start+ 1)
(defconstant +chunk-end+ 2)
(defconstant +parent+ 4)
(defconstant +root+ 8)
(defconstant +keyed-hash+ 16)
(defconstant +derive-key-context+ 32)
(defconstant +derive-key-material+ 64)

(defconstant +block-len+ 64)
(defconstant +chunk-len+ 1024)
;; 2^54 chunks of 1 KiB is 2^64 octets: no input this engine meets has more
(defconstant +max-depth+ 54)

(defparameter +schedule+
  ;; the message word each round reads in each position: +MSG-PERMUTATION+
  ;; composed with itself, once per round — precomputed so the compression
  ;; loop permutes nothing
  (let ((s (make-array '(7 16) :element-type '(unsigned-byte 8)))
        (cur (make-array 16 :initial-contents (loop for i below 16 collect i))))
    (dotimes (r 7 s)
      (dotimes (i 16) (setf (aref s r i) (aref cur i)))
      (setf cur (map 'vector (lambda (p) (aref cur p)) +msg-permutation+))))
  "The 7 rounds' message schedule, derived from +MSG-PERMUTATION+.")

;;; ------------------------------------------------------------------
;;; The compression function, BLAKE3 section 2.2
;;; ------------------------------------------------------------------

(declaim (inline %rotr32))
(defun %rotr32 (x n)
  (declare (type u32 x) (type (integer 1 31) n)
           (optimize speed (safety 0)))
  (logior (ash x (- n)) (ldb (byte 32 0) (ash x (- 32 n)))))

(defun %compress (cv m counter block-len flags out)
  "OUT (16 words) := the compression function of chaining value CV (8
   words), message block M (16 words), the 64-bit block COUNTER, BLOCK-LEN and
   FLAGS — BLAKE3 section 2.2: the state v0…v15 initialised from CV, IV0…3, the counter's
   two halves, the block length and the flags, seven rounds of G over the
   columns and then the diagonals, and the feed-forward `v_i ^= v_{i+8}' and
   `v_{i+8} ^= h_i'."
  (declare (type (u32-vector 8) cv) (type (u32-vector 16) m out)
           (type (unsigned-byte 64) counter) (type (integer 0 64) block-len)
           (type (unsigned-byte 8) flags)
           (optimize speed (safety 0)))
  (let ((schedule +schedule+)
        (iv +iv+)
        (v0 (aref cv 0)) (v1 (aref cv 1)) (v2 (aref cv 2)) (v3 (aref cv 3))
        (v4 (aref cv 4)) (v5 (aref cv 5)) (v6 (aref cv 6)) (v7 (aref cv 7))
        (v8 0) (v9 0) (v10 0) (v11 0)
        (v12 (ldb (byte 32 0) counter)) (v13 (ldb (byte 32 32) counter))
        (v14 block-len) (v15 flags))
    (declare (type (simple-array (unsigned-byte 8) (7 16)) schedule)
             (type (u32-vector 8) iv)
             (type u32 v0 v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v13 v14 v15))
    (setf v8 (aref iv 0) v9 (aref iv 1) v10 (aref iv 2) v11 (aref iv 3))
    (macrolet ((g (a b c d x y)
                 `(progn
                    (setf ,a (ldb (byte 32 0) (+ ,a ,b ,x)))
                    (setf ,d (%rotr32 (logxor ,d ,a) 16))
                    (setf ,c (ldb (byte 32 0) (+ ,c ,d)))
                    (setf ,b (%rotr32 (logxor ,b ,c) 12))
                    (setf ,a (ldb (byte 32 0) (+ ,a ,b ,y)))
                    (setf ,d (%rotr32 (logxor ,d ,a) 8))
                    (setf ,c (ldb (byte 32 0) (+ ,c ,d)))
                    (setf ,b (%rotr32 (logxor ,b ,c) 7))))
               (w (r i) `(aref m (aref schedule ,r ,i))))
      (dotimes (r 7)
        (g v0 v4 v8 v12 (w r 0) (w r 1))
        (g v1 v5 v9 v13 (w r 2) (w r 3))
        (g v2 v6 v10 v14 (w r 4) (w r 5))
        (g v3 v7 v11 v15 (w r 6) (w r 7))
        (g v0 v5 v10 v15 (w r 8) (w r 9))
        (g v1 v6 v11 v12 (w r 10) (w r 11))
        (g v2 v7 v8 v13 (w r 12) (w r 13))
        (g v3 v4 v9 v14 (w r 14) (w r 15))))
    (setf (aref out 0) (logxor v0 v8) (aref out 1) (logxor v1 v9)
          (aref out 2) (logxor v2 v10) (aref out 3) (logxor v3 v11)
          (aref out 4) (logxor v4 v12) (aref out 5) (logxor v5 v13)
          (aref out 6) (logxor v6 v14) (aref out 7) (logxor v7 v15)
          (aref out 8) (logxor v8 (aref cv 0)) (aref out 9) (logxor v9 (aref cv 1))
          (aref out 10) (logxor v10 (aref cv 2)) (aref out 11) (logxor v11 (aref cv 3))
          (aref out 12) (logxor v12 (aref cv 4)) (aref out 13) (logxor v13 (aref cv 5))
          (aref out 14) (logxor v14 (aref cv 6)) (aref out 15) (logxor v15 (aref cv 7)))
    out))

;;; ------------------------------------------------------------------
;;; The hasher: one chunk in progress, and the stack of subtree CVs
;;; ------------------------------------------------------------------

(defstruct (hasher (:constructor %make-hasher))
  "BLAKE3's incremental state, the BLAKE3 specification, section 5.1.2: the chunk being read and the stack of
   chaining values of the completed subtrees to its left."
  (key (make-array 8 :element-type '(unsigned-byte 32)) :type (u32-vector 8))
  (flags 0 :type (unsigned-byte 8))
  ;; the chunk in progress
  (cv (make-array 8 :element-type '(unsigned-byte 32)) :type (u32-vector 8))
  (chunk-counter 0 :type (unsigned-byte 64))
  (block (make-array 64 :element-type '(unsigned-byte 8)) :type (simple-array (unsigned-byte 8) (64)))
  (block-len 0 :type (integer 0 64))
  (blocks-compressed 0 :type (integer 0 16))
  ;; the subtree stack, +MAX-DEPTH+ chaining values of 8 words
  (stack (make-array (* 8 +max-depth+) :element-type '(unsigned-byte 32))
   :type (u32-vector 432))   ; 8 words × +MAX-DEPTH+
  (stack-len 0 :type (integer 0 54))
  ;; scratch: a message block as words, a compression output, and the
  ;; chaining value HASHER-FINALIZE walks up the stack with
  (m (make-array 16 :element-type '(unsigned-byte 32)) :type (u32-vector 16))
  (out (make-array 16 :element-type '(unsigned-byte 32)) :type (u32-vector 16))
  (root-cv (make-array 8 :element-type '(unsigned-byte 32)) :type (u32-vector 8)))

(defun %load-block-words (block len m)
  "M := the 64-octet BLOCK as 16 little-endian words, the octets past LEN
   zero (BLAKE3 section 2.1: a final block is padded with zeros)."
  (declare (type (simple-array (unsigned-byte 8) (64)) block) (type (integer 0 64) len)
           (type (u32-vector 16) m) (optimize speed (safety 0)))
  (fill block 0 :start len)
  (dotimes (i 16 m)
    (let ((j (* 4 i)))
      (setf (aref m i) (logior (aref block j) (ash (aref block (+ j 1)) 8)
                               (ash (aref block (+ j 2)) 16) (ash (aref block (+ j 3)) 24))))))

(defun %chunk-start-flag (h)
  (declare (type hasher h))
  (if (zerop (hasher-blocks-compressed h)) +chunk-start+ 0))

(defun %compress-buffered-block (h)
  "Compress the full block in H's buffer into the chunk's chaining value."
  (declare (type hasher h) (optimize speed (safety 0)))
  (let ((m (hasher-m h)) (out (hasher-out h)) (cv (hasher-cv h)))
    (%load-block-words (hasher-block h) +block-len+ m)
    (%compress cv m (hasher-chunk-counter h) +block-len+
               (logior (hasher-flags h) (%chunk-start-flag h)) out)
    (replace cv out :end2 8)
    (incf (hasher-blocks-compressed h))
    (setf (hasher-block-len h) 0)))

(defun %chunk-len (h)
  (declare (type hasher h))
  (+ (* +block-len+ (hasher-blocks-compressed h)) (hasher-block-len h)))

(defun %parent-cv (h left-index right)
  "RIGHT (8 words) := the chaining value of the parent node whose children
   are the stack entry at LEFT-INDEX and RIGHT — BLAKE3 section 2.5: block = left ‖ right,
   counter 0, length 64, the PARENT flag, the key as chaining value."
  (declare (type hasher h) (type (integer 0 53) left-index) (type (u32-vector 8) right)
           (optimize speed (safety 0)))
  (let ((m (hasher-m h)) (out (hasher-out h)) (stack (hasher-stack h)))
    (replace m stack :start2 (* 8 left-index) :end2 (* 8 (1+ left-index)))
    (replace m right :start1 8)
    (%compress (hasher-key h) m 0 +block-len+ (logior (hasher-flags h) +parent+) out)
    (replace right out :end2 8)))

(defun %finish-chunk (h)
  "Push the completed chunk's chaining value, merging completed subtrees —
   the BLAKE3 specification, section 5.1.2: `the number of trailing 0-bits in the new total number of chunks'
   is the number of merges — and start the next chunk."
  (declare (type hasher h) (optimize speed (safety 0)))
  (let ((m (hasher-m h)) (out (hasher-out h)) (cv (hasher-cv h)))
    (%load-block-words (hasher-block h) (hasher-block-len h) m)
    (%compress cv m (hasher-chunk-counter h) (hasher-block-len h)
               (logior (hasher-flags h) (%chunk-start-flag h) +chunk-end+) out)
    (replace cv out :end2 8)
    (let ((total (1+ (hasher-chunk-counter h))))
      (declare (type (unsigned-byte 64) total))
      (loop while (evenp total)
            do (decf (hasher-stack-len h))
               (%parent-cv h (hasher-stack-len h) cv)
               (setf total (ash total -1)))
      (replace (hasher-stack h) cv :start1 (* 8 (hasher-stack-len h)))
      (incf (hasher-stack-len h))
      (replace cv (hasher-key h))
      (incf (hasher-chunk-counter h))
      (setf (hasher-blocks-compressed h) 0 (hasher-block-len h) 0))))

(defun hasher-update (h octets &key (start 0) (end (length octets)))
  "Feed OCTETS[START, END) to the hasher H; return H. The exported, CHECKED
   entry: a wrong type or bound signals a TYPE-ERROR here rather than
   reaching %HASHER-UPDATE, whose (safety 0) loop would corrupt memory on
   it (PR #38 review, 2026-10-19)."
  (check-type h hasher)
  (check-type octets octets)
  (check-type start (integer 0))
  (check-type end (integer 0))
  (unless (<= start end (length octets))
    (error 'type-error :datum (list start end)
                       :expected-type `(integer ,start ,(length octets))))
  (%hasher-update h octets start end))

(defun %hasher-update (h octets start end)
  "Feed OCTETS[START, END) to the hasher H; return H. A chunk is finished
   only when more input follows it, so the last chunk stays in H for
   HASHER-FINALIZE to mark ROOT (BLAKE3 section 2.5). UNCHECKED, at (safety 0): its one
   caller, HASHER-UPDATE, has checked H, OCTETS and the bounds."
  (declare (type hasher h) (type octets octets) (type fixnum start end)
           (optimize speed (safety 0)))
  (let ((block (hasher-block h)) (i start))
    (declare (type fixnum i))
    (loop while (< i end)
          do (when (= (%chunk-len h) +chunk-len+) (%finish-chunk h))
             (when (= (hasher-block-len h) +block-len+) (%compress-buffered-block h))
             (let* ((len (hasher-block-len h))
                    (take (min (- +block-len+ len) (- end i))))
               (declare (type (integer 0 64) len) (type fixnum take))
               (replace block octets :start1 len :start2 i :end2 (+ i take))
               (setf (hasher-block-len h) (+ len take))
               (incf i take)))
    h))

(defun hasher-finalize (h &optional (length 32))
  "The first LENGTH octets of H's output (BLAKE3 section 2.6: the root node compressed
   with the ROOT flag and counters 0, 1, 2 … gives 64 octets each). Its
   working space is H's scratch; the chunk state and the stack are left as
   they were, so more input may follow (the BLAKE3 specification, section 5.1.2). The result is the only
   allocation."
  (declare (type hasher h) (type (integer 0) length) (optimize speed (safety 0)))
  (let* ((m (hasher-m h))
         (cv (replace (hasher-root-cv h) (hasher-cv h)))
         (out (hasher-out h))
         (result (make-array length :element-type '(unsigned-byte 8)))
         (flags (logior (hasher-flags h) (%chunk-start-flag h) +chunk-end+))
         (block-len (hasher-block-len h))
         (counter (hasher-chunk-counter h)))
    (declare (type (u32-vector 16) m out) (type (u32-vector 8) cv))
    ;; the root node is the last chunk, or the parents up the stack over it;
    ;; padding the buffer past BLOCK-LEN is harmless, HASHER-UPDATE writes
    ;; from BLOCK-LEN on
    (%load-block-words (hasher-block h) block-len m)
    (loop for k of-type fixnum from (1- (hasher-stack-len h)) downto 0
          do (%compress cv m counter block-len flags out)
             (replace m (hasher-stack h) :start2 (* 8 k) :end2 (* 8 (1+ k)))
             (replace m out :start1 8 :end2 8)
             (replace cv (hasher-key h))
             (setf counter 0 block-len +block-len+
                   flags (logior (hasher-flags h) +parent+)))
    (loop for pos of-type fixnum from 0 below length by 64
          for output-counter of-type (unsigned-byte 64) from 0
          do (%compress cv m output-counter block-len (logior flags +root+) out)
             (loop for k of-type fixnum from pos below (min length (+ pos 64))
                   for w = (aref out (ash (- k pos) -2))
                   do (setf (aref result k) (ldb (byte 8 (* 8 (logand (- k pos) 3))) w))))
    result))

(defun %key-words (key)
  (unless (and (typep key 'octets) (= (length key) 32))
    (error "BLAKE3: a key is 32 octets, not ~s" key))
  (let ((w (make-array 8 :element-type '(unsigned-byte 32))))
    (dotimes (i 8 w)
      (setf (aref w i) (loop for b below 4 sum (ash (aref key (+ (* 4 i) b)) (* 8 b)))))))

(defun make-hasher (&key key derive-key-context)
  "A fresh hasher in one of BLAKE3's three modes (BLAKE3 section 2.3): hash (neither
   argument), keyed_hash (KEY, 32 octets: the KEYED_HASH flag and the key as
   the chaining value) or derive_key (DERIVE-KEY-CONTEXT, a string: the
   context hashed with DERIVE_KEY_CONTEXT gives the key, and the material is
   hashed under it with DERIVE_KEY_MATERIAL)."
  (let ((h (%make-hasher)))
    (cond (key (replace (hasher-key h) (%key-words key))
               (setf (hasher-flags h) +keyed-hash+))
          (derive-key-context
           (let ((ctx (%make-hasher)))
             (replace (hasher-key ctx) +iv+) (replace (hasher-cv ctx) +iv+)
             (setf (hasher-flags ctx) +derive-key-context+)
             (hasher-update ctx (coerce (babel:string-to-octets derive-key-context :encoding :utf-8)
                                        'octets))
             (replace (hasher-key h) (%key-words (hasher-finalize ctx 32)))
             (setf (hasher-flags h) +derive-key-material+)))
          (t (replace (hasher-key h) +iv+)))
    (replace (hasher-cv h) (hasher-key h))
    h))

(defun blake3 (octets &key key derive-key-context (length 32))
  "BLAKE3 of OCTETS: the first LENGTH octets of its output (32, the default
   digest length, BLAKE3 section 2.6), in the mode KEY or DERIVE-KEY-CONTEXT selects."
  (hasher-finalize (hasher-update (make-hasher :key key :derive-key-context derive-key-context)
                                  (coerce octets 'octets))
                   length))

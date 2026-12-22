;;;; quic/src/crypto.lisp — the cryptography QUIC asks of TLS 1.3: HKDF
;;;; (RFC 5869), HKDF-Expand-Label (RFC 8446 §7.1), and the two AEADs QUIC
;;;; protects packets with, AES-128-GCM and ChaCha20-Poly1305 (RFC 8439).
;;;;
;;;; AES, GCM, HMAC, SHA-256 and Poly1305 are ironclad's. The ChaCha20 block
;;;; function is written here (RFC 8439 §2.3): header protection runs it with
;;;; a block counter taken from the packet (RFC 9001 §5.4.4), anywhere in 32
;;;; bits, which a stream cipher's keystream cannot be skipped to.

(in-package #:cl-selvedge-quic)

;;; ── HKDF ────────────────────────────────────────────────────────────

(defun hmac (key data &optional (digest :sha256))
  (let ((mac (ironclad:make-hmac key digest)))
    (ironclad:update-hmac mac data)
    (ironclad:hmac-digest mac)))

(defun hkdf-extract (salt ikm &optional (digest :sha256))
  "RFC 5869 §2.2: PRK = HMAC-Hash(salt, IKM)."
  (hmac salt ikm digest))

(defun hkdf-expand (prk info length &optional (digest :sha256))
  "RFC 5869 §2.3: the first LENGTH octets of T(1) | T(2) | ..., where
T(i) = HMAC-Hash(PRK, T(i-1) | info | i)."
  ;; RFC 5869 §2.3: "L ... <= 255*HashLen"; the block counter is one octet.
  (let ((most (* 255 (ironclad:digest-length digest))))
    (when (> length most)
      (error "HKDF-Expand gives at most ~d octets with ~a (RFC 5869 §2.3), not ~d." most digest length)))
  (let ((out (make-octets 0))
        (previous (make-octets 0)))
    (loop for i from 1
          while (< (length out) length)
          do (setf previous (hmac prk (octets previous info i) digest)
                   out (octets out previous)))
    (subseq out 0 length)))

(defun hkdf-expand-label (secret label context length &optional (digest :sha256))
  "RFC 8446 §7.1: HKDF-Expand(Secret, HkdfLabel, Length), where HkdfLabel is
the length as two bytes, then \"tls13 \" and LABEL as a vector of one-byte
length, then CONTEXT as a vector of one-byte length. LABEL is a string,
CONTEXT octets."
  (let ((full-label (sb-ext:string-to-octets (concatenate 'string "tls13 " label) :external-format :ascii)))
    (hkdf-expand secret
                 (octets (integer-octets length 2)
                         (length full-label) full-label
                         (length context) context)
                 length digest)))

;;; ── ChaCha20 (RFC 8439 §2.3) ────────────────────────────────────────

(declaim (inline rotl32))
(defun rotl32 (x n)
  (ldb (byte 32 0) (logior (ash x n) (ash x (- n 32)))))

(defun quarter-round (s a b c d)
  "RFC 8439 §2.1 on words A, B, C and D of the state S, as RFC 8439 §2.2
applies it."
  (declare (type (simple-array (unsigned-byte 32) (16)) s))
  (setf (aref s a) (ldb (byte 32 0) (+ (aref s a) (aref s b))) (aref s d) (rotl32 (logxor (aref s d) (aref s a)) 16)
        (aref s c) (ldb (byte 32 0) (+ (aref s c) (aref s d))) (aref s b) (rotl32 (logxor (aref s b) (aref s c)) 12)
        (aref s a) (ldb (byte 32 0) (+ (aref s a) (aref s b))) (aref s d) (rotl32 (logxor (aref s d) (aref s a)) 8)
        (aref s c) (ldb (byte 32 0) (+ (aref s c) (aref s d))) (aref s b) (rotl32 (logxor (aref s b) (aref s c)) 7)))

(defun little-endian-words (octets count)
  (let ((words (make-array count :element-type '(unsigned-byte 32))))
    (dotimes (i count words)
      (setf (aref words i)
            (logior (aref octets (* 4 i)) (ash (aref octets (+ 1 (* 4 i))) 8)
                    (ash (aref octets (+ 2 (* 4 i))) 16) (ash (aref octets (+ 3 (* 4 i))) 24))))))

(defun chacha20-state (key counter nonce)
  "RFC 8439 §2.3: the constants, the KEY's eight words, the block COUNTER,
the NONCE's three words, each little-endian."
  (let ((state (make-array 16 :element-type '(unsigned-byte 32))))
    (replace state '(#x61707865 #x3320646e #x79622d32 #x6b206574))
    (replace state (little-endian-words key 8) :start1 4)
    (setf (aref state 12) counter)
    (replace state (little-endian-words nonce 3) :start1 13)
    state))

(defun chacha20-rounds (state)
  "STATE after RFC 8439 §2.3's twenty rounds, without the final addition."
  (let ((s (copy-seq state)))
    (dotimes (i 10 s)
      (quarter-round s 0 4 8 12) (quarter-round s 1 5 9 13)
      (quarter-round s 2 6 10 14) (quarter-round s 3 7 11 15)
      (quarter-round s 0 5 10 15) (quarter-round s 1 6 11 12)
      (quarter-round s 2 7 8 13) (quarter-round s 3 4 9 14))))

(defun chacha20-block (key counter nonce)
  "RFC 8439 §2.3: the 64-octet block of KEY (32 octets), the block COUNTER
and NONCE (12 octets): the state after twenty rounds plus the state before,
serialized little-endian."
  (let* ((state (chacha20-state key counter nonce))
         (mixed (chacha20-rounds state))
         (out (make-octets 64)))
    (dotimes (i 16 out)
      (let ((word (ldb (byte 32 0) (+ (aref mixed i) (aref state i)))))
        (dotimes (j 4)
          (setf (aref out (+ (* 4 i) j)) (ldb (byte 8 (* 8 j)) word)))))))

(defun chacha20-encrypt (key counter nonce plaintext)
  "RFC 8439 §2.4: PLAINTEXT exclusive-ored with the key stream of blocks
COUNTER, COUNTER + 1, ..."
  (let ((out (copy-seq plaintext)))
    (loop for start from 0 below (length out) by 64
          for block = (chacha20-block key (+ counter (floor start 64)) nonce)
          do (loop for i from start below (min (length out) (+ start 64))
                   do (setf (aref out i) (logxor (aref out i) (aref block (- i start))))))
    out))

;;; ── The AEADs ───────────────────────────────────────────────────────

(defun pad16 (octets)
  (make-octets (mod (- (length octets)) 16)))

(defun little-endian-octets (value length)
  (let ((out (make-octets length)))
    (dotimes (i length out) (setf (aref out i) (ldb (byte 8 (* 8 i)) value)))))

(defun chacha20-poly1305-tag (key nonce aad ciphertext)
  "RFC 8439 §2.8: Poly1305, keyed by the first 32 octets of block 0
(RFC 8439 §2.6), over the AAD and CIPHERTEXT each padded to 16 octets, then their
lengths as 8 octets little-endian."
  (let ((mac (ironclad:make-mac :poly1305 (subseq (chacha20-block key 0 nonce) 0 32))))
    (ironclad:update-mac mac (octets aad (pad16 aad) ciphertext (pad16 ciphertext)
                                     (little-endian-octets (length aad) 8)
                                     (little-endian-octets (length ciphertext) 8)))
    (ironclad:produce-mac mac)))

(defun aead-seal (aead key nonce aad plaintext)
  "PLAINTEXT encrypted and authenticated under AEAD (:AES-128-GCM or
:CHACHA20-POLY1305) with KEY, NONCE and associated data AAD: the ciphertext
followed by the 16-octet tag."
  (ecase aead
    (:aes-128-gcm
     (let ((mode (ironclad:make-authenticated-encryption-mode
                  :gcm :cipher-name :aes :key key :initialization-vector nonce)))
       (ironclad:process-associated-data mode aad)
       (let ((ciphertext (ironclad:encrypt-message mode plaintext)))
         (octets ciphertext (ironclad:produce-tag mode)))))
    (:chacha20-poly1305
     ;; RFC 8439 §2.8: the plaintext from block 1
     (let ((ciphertext (chacha20-encrypt key 1 nonce plaintext)))
       (octets ciphertext (chacha20-poly1305-tag key nonce aad ciphertext))))))

(defun aead-open (aead key nonce aad sealed)
  "The plaintext SEALED (ciphertext and tag, as AEAD-SEAL gives them) holds,
or NIL when its tag does not authenticate it and AAD."
  (when (< (length sealed) 16) (return-from aead-open nil))
  (let ((ciphertext (subseq sealed 0 (- (length sealed) 16)))
        (tag (subseq sealed (- (length sealed) 16))))
    (ecase aead
      (:aes-128-gcm
       (let ((mode (ironclad:make-authenticated-encryption-mode
                    :gcm :cipher-name :aes :key key :initialization-vector nonce)))
         (ironclad:process-associated-data mode aad)
         (let ((plaintext (ironclad:decrypt-message mode ciphertext)))
           (and (ironclad:constant-time-equal (ironclad:produce-tag mode) tag) plaintext))))
      (:chacha20-poly1305
       (and (ironclad:constant-time-equal (chacha20-poly1305-tag key nonce aad ciphertext) tag)
            (chacha20-encrypt key 1 nonce ciphertext))))))

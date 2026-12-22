;;;; quic/src/protection.lisp — RFC 9001 §5, Packet Protection.
;;;;
;;;; Each packet's payload is sealed by an AEAD under keys derived from a TLS
;;;; secret (§5.1); Initial packets' secrets come from the client's first
;;;; Destination Connection ID and a salt every endpoint knows (§5.2), so
;;;; they protect against tampering but not against an observer. The nonce
;;;; is the IV exclusive-ored with the packet number (§5.3). Then header
;;;; protection hides the packet number and the low bits of the first byte
;;;; under a mask made from a sample of the sealed payload (§5.4).

(in-package #:cl-selvedge-quic)

(defparameter +initial-salt+ (hex-octets "38762cf7f55934b34d179ae6a4c80cadccbb7f0a")
  "QUIC version 1's initial salt (§5.2).")

(defparameter +retry-integrity-key+ (hex-octets "be0c690b9f66575a1d766b54e368c84e")
  "The key of a Retry packet's integrity tag in QUIC version 1 (§5.8).")

(defparameter +retry-integrity-nonce+ (hex-octets "461599d35d632bf2239825bb")
  "The nonce of a Retry packet's integrity tag in QUIC version 1 (§5.8).")

(defstruct packet-keys
  "What protects one direction's packets in one packet number space (§5.1):
the AEAD, its KEY and IV, the header protection key HP, and KU, the secret
the next key update derives from (§6.1)."
  aead key iv hp ku)

(defun aead-key-length (aead)
  (ecase aead (:aes-128-gcm 16) (:chacha20-poly1305 32)))

(defun derive-packet-keys (secret &optional (aead :aes-128-gcm))
  "The packet protection keys SECRET gives (§5.1): \"quic key\", \"quic iv\"
and \"quic hp\" by HKDF-Expand-Label (RFC 8446 §7.1), the IV 12 octets, the
key and header protection key as long as the AEAD's key; and \"quic ku\",
the next secret (§6.1)."
  (let ((length (aead-key-length aead)))
    (make-packet-keys :aead aead
                      :key (hkdf-expand-label secret "quic key" (make-octets 0) length)
                      :iv (hkdf-expand-label secret "quic iv" (make-octets 0) 12)
                      :hp (hkdf-expand-label secret "quic hp" (make-octets 0) length)
                      :ku (hkdf-expand-label secret "quic ku" (make-octets 0) (length secret)))))

(defun next-packet-keys (keys)
  "§6.1: the keys of the next key phase after KEYS: a packet protection key
and IV from the next secret (KEYS' \"quic ku\"), the header protection key
unchanged (§6: it is not updated), and the secret after that."
  (let ((next (derive-packet-keys (packet-keys-ku keys) (packet-keys-aead keys))))
    (setf (packet-keys-hp next) (packet-keys-hp keys))
    next))

(defun initial-secrets (destination-connection-id)
  "§5.2: (values INITIAL-SECRET CLIENT-SECRET SERVER-SECRET) from the
Destination Connection ID of the client's first Initial packet."
  (let ((initial (hkdf-extract +initial-salt+ destination-connection-id)))
    (values initial
            (hkdf-expand-label initial "client in" (make-octets 0) 32)
            (hkdf-expand-label initial "server in" (make-octets 0) 32))))

(defun packet-nonce (iv packet-number)
  "§5.3: the IV exclusive-ored with the packet number, left-padded to the
IV's length."
  (xor-octets iv (integer-octets packet-number (length iv))))

(defun header-protection-mask (keys sample)
  "§5.4.1: the five-octet mask for SAMPLE (16 octets of the sealed payload):
AES-ECB of the sample under HP (§5.4.3), or ChaCha20 under HP with the
sample's first four octets, little-endian, as the block counter and the rest
as the nonce, of five zero octets (§5.4.4)."
  (ecase (packet-keys-aead keys)
    (:aes-128-gcm
     (let ((block (copy-seq sample)))
       (ironclad:encrypt-in-place (ironclad:make-cipher :aes :key (packet-keys-hp keys) :mode :ecb) block)
       (subseq block 0 5)))
    (:chacha20-poly1305
     (let ((counter (logior (aref sample 0) (ash (aref sample 1) 8)
                            (ash (aref sample 2) 16) (ash (aref sample 3) 24))))
       (subseq (chacha20-block (packet-keys-hp keys) counter (subseq sample 4 16)) 0 5)))))

(defun long-header-p (first-byte)
  "Is the packet whose first byte is FIRST-BYTE a long header packet, its
most significant bit set (RFC 9000 §17.2)?"
  (logbitp 7 first-byte))

(defun long-header-pn-offset (packet &optional (start 0))
  "For the long header packet at START in PACKET, an Initial, 0-RTT or
Handshake packet (RFC 9000 §17.2): (values PN-OFFSET END), the index of its
Packet Number field and of the end of the packet, which its Length field
gives (the packet number and the payload)."
  (let* ((type (ldb (byte 2 4) (aref packet start)))
         (at (+ start 5))                                     ; the first byte, the version
         (at (+ at 1 (aref packet at)))                       ; the Destination Connection ID
         (at (+ at 1 (aref packet at))))                      ; the Source Connection ID
    (when (= type 0)
      ;; an Initial packet's Token (RFC 9000 §17.2.2)
      (multiple-value-bind (token-length next) (decode-varint packet at)
        (setf at (+ next token-length))))
    (multiple-value-bind (length next) (decode-varint packet at)
      (values next (+ next length)))))

(defun protect-packet (keys header payload packet-number)
  "The packet HEADER (its Packet Number field last, the low bits of its first
byte giving its length) and PAYLOAD make, protected under KEYS: the payload
sealed with the header as associated data (§5.3), then the header protected
with a mask from the sample four octets after the packet number's start
(§5.4.2), on the low four bits of a long header's first byte or five of a
short one's, and on the packet number (§5.4.1)."
  (let* ((pn-length (1+ (ldb (byte 2 0) (aref header 0))))
         (pn-offset (- (length header) pn-length))
         (sealed (aead-seal (packet-keys-aead keys) (packet-keys-key keys)
                            (packet-nonce (packet-keys-iv keys) packet-number) header payload))
         (packet (octets header sealed))
         (mask (header-protection-mask keys (subseq packet (+ pn-offset 4) (+ pn-offset 20)))))
    (setf (aref packet 0) (logxor (aref packet 0)
                                  (logand (aref mask 0) (if (long-header-p (aref packet 0)) #x0f #x1f))))
    (dotimes (i pn-length packet)
      (setf (aref packet (+ pn-offset i)) (logxor (aref packet (+ pn-offset i)) (aref mask (1+ i)))))))

(defun unprotect-packet (keys packet pn-offset &key largest-pn (end (length packet)))
  "The packet in PACKET up to END, its Packet Number field at PN-OFFSET,
unprotected under KEYS (§5.4, §5.3): (values HEADER PAYLOAD PACKET-NUMBER),
the packet number recovered from LARGEST-PN, the largest received in its
space (RFC 9000 §17.1); or NIL when the payload does not authenticate."
  (let* ((mask (header-protection-mask keys (subseq packet (+ pn-offset 4) (+ pn-offset 20))))
         (first (logxor (aref packet 0)
                        (logand (aref mask 0) (if (long-header-p (aref packet 0)) #x0f #x1f))))
         (pn-length (1+ (ldb (byte 2 0) first)))
         (header (subseq packet 0 (+ pn-offset pn-length))))
    (setf (aref header 0) first)
    (dotimes (i pn-length)
      (setf (aref header (+ pn-offset i)) (logxor (aref header (+ pn-offset i)) (aref mask (1+ i)))))
    (let* ((packet-number (decode-packet-number largest-pn
                                                (octets-integer header :start pn-offset)
                                                (* 8 pn-length)))
           (payload (aead-open (packet-keys-aead keys) (packet-keys-key keys)
                               (packet-nonce (packet-keys-iv keys) packet-number)
                               header (subseq packet (length header) end))))
      (and payload (values header payload packet-number)))))

(defun packet-key-phase (keys packet pn-offset)
  "The Key Phase bit of the short-header packet in PACKET (RFC 9000 §17.3.1,
the first octet's 0x04), read under KEYS' header protection, which no key
update changes (§6): which keys to open it with, before opening it."
  (let ((mask (header-protection-mask keys (subseq packet (+ pn-offset 4) (+ pn-offset 20)))))
    (ldb (byte 1 2) (logxor (aref packet 0) (logand (aref mask 0) #x1f)))))

(defun retry-integrity-tag (original-destination-connection-id retry)
  "§5.8: the integrity tag of RETRY, a Retry packet without its tag: AES-128-GCM
under the fixed key and nonce of no plaintext, with the Retry pseudo-packet
(the client's original Destination Connection ID, its length first, then
the Retry packet) as associated data."
  (aead-seal :aes-128-gcm +retry-integrity-key+ +retry-integrity-nonce+
             (octets (length original-destination-connection-id) original-destination-connection-id retry)
             (make-octets 0)))

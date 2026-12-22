;;;; quic/src/rsa.lisp — RSA signatures verified as RFC 8017 says: RSASSA-
;;;; PKCS1-v1_5 (RFC 8017 §8.2.2, the signatures of most certificates) and
;;;; RSASSA-PSS with MGF1 (RFC 8017 §8.1.2, TLS 1.3's rsa_pss_rsae_*). Only
;;;; verification: a client checks what others signed. The modular power is
;;;; ironclad's EXPT-MOD.

(in-package #:cl-selvedge-quic)

(defparameter +digest-info-prefixes+
  '((:sha256 . "3031300d060960864801650304020105000420")
    (:sha384 . "3041300d060960864801650304020205000430")
    (:sha512 . "3051300d060960864801650304020305000440"))
  "RFC 8017 §9.2, Note 1: the DER of a DigestInfo up to the hash itself,
for each hash a certificate is signed with.")

(defun rsa-open (n e signature)
  "RFC 8017 §8.2.2 step 2: the signature as an integer below N (else NIL,
§5.2.2's \"signature representative out of range\"), raised to E mod N,
written back in as many octets as N takes (I2OSP). NIL too when the
signature is not exactly that long (step 1)."
  (let ((k (ceiling (integer-length n) 8)))
    (when (= (length signature) k)
      (let ((s (octets-integer signature)))
        (when (< s n)
          (integer-octets (ironclad:expt-mod s e n) k))))))

(defun rsa-pkcs1-verify (n e message signature &optional (digest :sha256))
  "RFC 8017 §8.2.2: does SIGNATURE sign MESSAGE's DIGEST under the public
key (N, E) with RSASSA-PKCS1-v1_5? The encoded message is rebuilt
(EMSA-PKCS1-v1_5, RFC 8017 §9.2: 0x00 0x01, padding of 0xff, 0x00, the
DigestInfo) and compared whole, never parsed, so no lax reading of the
padding lets a forgery through."
  (let ((em (rsa-open n e signature))
        (prefix (cdr (assoc digest +digest-info-prefixes+))))
    (and em prefix
         (let* ((info (octets (hex-octets prefix) (ironclad:digest-sequence digest message)))
                (padding (- (length em) (length info) 3)))
           (and (>= padding 8)
                (equalp em (octets 0 1 (make-octets padding #xff) 0 info)))))))

(defun mgf1 (seed length &optional (digest :sha256))
  "RFC 8017 §B.2.1: LENGTH octets of the hashes of SEED and a counter."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for counter from 0
          while (< (length out) length)
          do (loop for o across (ironclad:digest-sequence digest (octets seed (integer-octets counter 4)))
                   do (vector-push-extend o out)))
    (subseq (coerce out 'octets) 0 length)))

(defun rsa-pss-verify (n e message signature &key (digest :sha256) (salt-length 32))
  "RFC 8017 §8.1.2: does SIGNATURE sign MESSAGE under (N, E) with RSASSA-PSS,
DIGEST and MGF1 of it, a salt of SALT-LENGTH octets? EMSA-PSS-VERIFY (RFC
8017 §9.1.2), each of its steps that can say inconsistent saying so."
  (let* ((mod-bits (integer-length n))
         (em-bits (1- mod-bits))
         (em-length (ceiling em-bits 8))
         (h-length (ironclad:digest-length digest))
         (opened (rsa-open n e signature)))
    (and opened
         ;; I2OSP to emLen: when modBits - 1 is a multiple of 8, the
         ;; opened value has one leading zero octet more
         (or (= (length opened) em-length) (zerop (aref opened 0)))
         (let ((em (subseq opened (- (length opened) em-length))))
           (and (>= em-length (+ h-length salt-length 2))                ; step 3
                (= (aref em (1- em-length)) #xbc)                         ; step 4
                (let* ((masked (subseq em 0 (- em-length h-length 1)))    ; step 5
                       (h (subseq em (- em-length h-length 1) (1- em-length)))
                       (unused (- (* 8 em-length) em-bits)))
                  (and (zerop (ldb (byte unused (- 8 unused)) (aref masked 0))) ; step 6
                       (let ((db (map 'octets #'logxor masked (mgf1 h (length masked) digest)))) ; steps 7, 8
                         (setf (aref db 0) (ldb (byte (- 8 unused) 0) (aref db 0))) ; step 9
                         (let ((zeros (- em-length h-length salt-length 2)))
                           (and (every #'zerop (subseq db 0 zeros))       ; step 10
                                (= (aref db zeros) 1)
                                (let ((salt (subseq db (- (length db) salt-length)))) ; step 11
                                  ;; steps 12-14
                                  (equalp h (ironclad:digest-sequence
                                             digest (octets (make-octets 8)
                                                            (ironclad:digest-sequence digest message)
                                                            salt))))))))))))))

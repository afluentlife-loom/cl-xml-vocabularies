;;;; quic/src/tls.lisp — the TLS 1.3 (RFC 8446) a QUIC server needs: its
;;;; handshake messages, their extensions, the key schedule, and the
;;;; key exchange and signatures it uses. QUIC carries the handshake
;;;; messages in CRYPTO frames, without TLS's records, and takes its packet
;;;; keys from the traffic secrets (the QUIC side is in quic.lisp).
;;;;
;;;; The subset: TLS_AES_128_GCM_SHA256 (RFC 8446 §9.1's mandatory cipher suite),
;;;; the x25519 group, and a server that signs with ECDSA P-256; enough of
;;;; each message to read a client's and write a server's. §4's handshake
;;;; messages are written in §3's presentation language: a vector's length
;;;; first, in as many octets as its ceiling needs.

(in-package #:cl-selvedge-quic)

;;; ── Alerts ──────────────────────────────────────────────────────────

(defparameter +alerts+
  '((10 . "unexpected_message") (40 . "handshake_failure") (42 . "bad_certificate") (43 . "unsupported_certificate")
    (45 . "certificate_expired") (47 . "illegal_parameter") (48 . "unknown_ca") (50 . "decode_error") (51 . "decrypt_error")
    (70 . "protocol_version") (80 . "internal_error") (109 . "missing_extension")
    (110 . "unsupported_extension") (120 . "no_application_protocol"))
  "The alerts this TLS sends (§6.2's AlertDescription).")

(defun tls-alert (name format &rest arguments)
  "Fail the handshake with the alert NAME: in QUIC a connection error whose
code is 0x0100 plus the alert (RFC 9001 §4.8)."
  (let ((alert (car (rassoc name +alerts+ :test #'string=))))
    (error 'quic-error :code (+ #x100 alert)
                       :reason (format nil "TLS ~a: ~?" name format arguments))))

;;; ── Reading and writing §3's vectors ────────────────────────────────

(defstruct (tls-reader (:constructor tls-reader (octets &optional (position 0) (end (length octets)))))
  octets position end)

(defun read-uint (reader n)
  "An N-octet unsigned integer; decode_error past the end (§6.2)."
  (let ((at (tls-reader-position reader)))
    (when (> (+ at n) (tls-reader-end reader))
      (tls-alert "decode_error" "a message ends early"))
    (setf (tls-reader-position reader) (+ at n))
    (octets-integer (tls-reader-octets reader) :start at :end (+ at n))))

(defun read-opaque (reader length-octets &key (min 0) max)
  "A vector of octets, its length first in LENGTH-OCTETS octets (§3.4),
within MIN and MAX."
  (let* ((length (read-uint reader length-octets))
         (at (tls-reader-position reader)))
    (when (or (< length min) (and max (> length max)) (> (+ at length) (tls-reader-end reader)))
      (tls-alert "decode_error" "a vector of ~d octets" length))
    (setf (tls-reader-position reader) (+ at length))
    (subseq (tls-reader-octets reader) at (+ at length))))

(defun reader-finished-p (reader)
  (>= (tls-reader-position reader) (tls-reader-end reader)))

(defun expect-end (reader what)
  (unless (reader-finished-p reader)
    (tls-alert "decode_error" "~a has octets after its end" what)))

(defun read-list (octets function)
  "Read OCTETS to their end with FUNCTION of a reader, collecting each."
  (let ((reader (tls-reader octets)))
    (loop until (reader-finished-p reader) collect (funcall function reader))))

(defun uint (value n) (integer-octets value n))

(defun opaque (data length-octets)
  "DATA as a vector, its length first in LENGTH-OCTETS octets (§3.4)."
  (octets (uint (length data) length-octets) data))

(defun uint16-list (values) (apply #'octets (mapcar (lambda (v) (uint v 2)) values)))

;;; ── Names ───────────────────────────────────────────────────────────

(defparameter +handshake-types+
  '((1 . :client-hello) (2 . :server-hello) (4 . :new-session-ticket) (5 . :end-of-early-data)
    (8 . :encrypted-extensions) (11 . :certificate) (13 . :certificate-request)
    (15 . :certificate-verify) (20 . :finished) (24 . :key-update) (254 . :message-hash))
  "§4's HandshakeType.")

(defparameter +extension-types+
  '((0 . :server-name) (10 . :supported-groups) (13 . :signature-algorithms)
    (16 . :application-layer-protocol-negotiation) (41 . :pre-shared-key) (42 . :early-data)
    (43 . :supported-versions) (44 . :cookie) (45 . :psk-key-exchange-modes) (51 . :key-share)
    (57 . :quic-transport-parameters))
  "§4.2's ExtensionType, as far as this TLS reads, and RFC 9001 §8.2's
quic_transport_parameters (57).")

(defconstant +tls13+ #x0304 "§4.2.1: TLS 1.3's version.")
(defconstant +tls-aes-128-gcm-sha256+ #x1301 "§B.4.")
(defconstant +x25519+ #x001d "§4.2.7's NamedGroup x25519.")
(defconstant +ecdsa-secp256r1-sha256+ #x0403 "§4.2.3's SignatureScheme.")

(defun handshake-type (code) (cdr (assoc code +handshake-types+)))
(defun handshake-code (type) (car (rassoc type +handshake-types+)))
(defun extension-type (code) (or (cdr (assoc code +extension-types+)) code))
(defun extension-code (type) (if (integerp type) type (car (rassoc type +extension-types+))))

;;; ── Handshake messages (§4) ─────────────────────────────────────────

(defun handshake-message (type body)
  "§4's Handshake: its type, its length in three octets, its body."
  (octets (uint (handshake-code type) 1) (opaque body 3)))

(defun read-handshake-messages (octets &key (start 0))
  "The whole handshake messages at START in OCTETS, each (TYPE BODY
MESSAGE), MESSAGE its octets as the transcript takes them; and the index
after the last whole one (a CRYPTO stream may end inside a message)."
  (let ((messages '()))
    (loop
      (when (> (+ start 4) (length octets)) (return))
      (let ((length (octets-integer octets :start (1+ start) :end (+ start 4))))
        (when (> (+ start 4 length) (length octets)) (return))
        (let ((type (handshake-type (aref octets start))))
          (unless type (tls-alert "decode_error" "an unknown handshake message type ~d" (aref octets start)))
          (push (list type (subseq octets (+ start 4) (+ start 4 length)) (subseq octets start (+ start 4 length)))
                messages))
        (incf start (+ 4 length))))
    (values (nreverse messages) start)))

;;; ── Extensions (§4.2) ───────────────────────────────────────────────

(defun read-extensions (reader &key (min 0))
  "An extension block: an alist of (TYPE . DATA). Two of one type are
illegal_parameter (§4.2)."
  (let ((extensions (read-list (read-opaque reader 2 :min min)
                               (lambda (r) (cons (extension-type (read-uint r 2)) (read-opaque r 2))))))
    (when (/= (length extensions) (length (remove-duplicates extensions :key #'car)))
      (tls-alert "illegal_parameter" "an extension twice in one block (§4.2)"))
    extensions))

(defun encode-extensions (extensions)
  (opaque (apply #'octets (mapcar (lambda (e) (octets (uint (extension-code (car e)) 2) (opaque (cdr e) 2)))
                                  extensions))
          2))

(defun extension (extensions type) (cdr (assoc type extensions)))

;;; §4.2.1
(defun client-supported-versions (data)
  (read-list (read-opaque (tls-reader data) 1 :min 2) (lambda (r) (read-uint r 2))))

;;; §4.2.8
(defun client-key-shares (data)
  "A ClientHello's key_share: its KeyShareEntry list, each (GROUP . KEY)."
  (read-list (read-opaque (tls-reader data) 2)
             (lambda (r) (cons (read-uint r 2) (read-opaque r 2 :min 1)))))

(defun server-key-share (group key)
  (octets (uint group 2) (opaque key 2)))

;;; §4.2.3, §4.2.7
(defun read-uint16-list (data)
  (read-list (read-opaque (tls-reader data) 2 :min 2) (lambda (r) (read-uint r 2))))

(defun alpn-protocols (data)
  "RFC 9001 §8.1's ALPN extension: RFC 7301's ProtocolNameList, each name
a string."
  (read-list (read-opaque (tls-reader data) 2 :min 2)
             (lambda (r) (map 'string #'code-char (read-opaque r 1 :min 1)))))

(defun alpn-extension (protocol)
  (let ((name (map '(vector (unsigned-byte 8)) #'char-code protocol)))
    (opaque (opaque name 1) 2)))

;;; ── ClientHello and ServerHello (§4.1.2, §4.1.3) ────────────────────

(defun read-client-hello (body)
  "A ClientHello's BODY as a plist: :random, :legacy-session-id,
:cipher-suites, :extensions."
  (let ((r (tls-reader body)))
    (let ((version (read-uint r 2)))
      (unless (= version #x0303) (tls-alert "protocol_version" "legacy_version ~4,'0x (§4.1.2)" version)))
    (prog1 (list :random (subseq (read-opaque-fixed r 32) 0)
                 :legacy-session-id (read-opaque r 1 :max 32)
                 :cipher-suites (read-list (read-opaque r 2 :min 2) (lambda (r) (read-uint r 2)))
                 :legacy-compression-methods (read-opaque r 1 :min 1)
                 :extensions (read-extensions r :min 8))
      (expect-end r "a ClientHello"))))

(defun read-opaque-fixed (reader n)
  (let ((at (tls-reader-position reader)))
    (read-uint reader n)
    (subseq (tls-reader-octets reader) at (+ at n))))

(defun server-hello (random legacy-session-id cipher-suite extensions)
  "§4.1.3's ServerHello body: legacy_version 0x0303, RANDOM, the client's
session ID echoed, CIPHER-SUITE, compression 0, EXTENSIONS (an alist, in
order)."
  (octets (uint #x0303 2) random (opaque legacy-session-id 1) (uint cipher-suite 2) (uint 0 1)
          (encode-extensions extensions)))

(defparameter +hello-retry-request-random+
  (ironclad:digest-sequence :sha256 (map '(vector (unsigned-byte 8)) #'char-code "HelloRetryRequest"))
  "§4.1.3: a HelloRetryRequest is a ServerHello whose Random is the SHA-256
of \"HelloRetryRequest\".")

(defun hello-retry-request (legacy-session-id cipher-suite group &key cookie)
  "§4.1.4's HelloRetryRequest, as a whole handshake message: a ServerHello
of the special Random, the client's session ID echoed, CIPHER-SUITE, its
supported_versions TLS 1.3 and a key_share naming only the GROUP the
client is to send a share for (§4.2.8), and a COOKIE when given (§4.2.2)."
  (handshake-message
   :server-hello
   (server-hello +hello-retry-request-random+ legacy-session-id cipher-suite
                 ;; in RFC 8448 §5's order
                 (append (list (cons :key-share (uint group 2)))
                         (and cookie (list (cons :cookie (opaque cookie 2))))
                         (list (cons :supported-versions (uint +tls13+ 2)))))))

(defun message-hash (client-hello)
  "§4.4.1: after a HelloRetryRequest the first ClientHello stands in the
transcript as a message_hash message holding its hash."
  (handshake-message :message-hash (sha256 client-hello)))

(defun supported-groups (data)
  "§4.2.7's supported_groups: the NamedGroups the client takes, in its order."
  (read-uint16-list data))

(defun read-server-hello (body)
  (let ((r (tls-reader body)))
    (read-uint r 2)
    (prog1 (list :random (read-opaque-fixed r 32)
                 :legacy-session-id-echo (read-opaque r 1 :max 32)
                 :cipher-suite (read-uint r 2)
                 :legacy-compression-method (read-uint r 1)
                 :extensions (read-extensions r :min 6))
      (expect-end r "a ServerHello"))))

;;; ── The server's other messages (§4.3.1, §4.4) ──────────────────────

(defun encrypted-extensions (extensions)
  "§4.3.1."
  (encode-extensions extensions))

(defun read-encrypted-extensions (body)
  (let ((r (tls-reader body)))
    (prog1 (read-extensions r) (expect-end r "EncryptedExtensions"))))

(defun certificate-message (certificates &key (context (make-octets 0)))
  "§4.4.2: CERTIFICATES (each X.509 DER), the server's first, no
extensions on any."
  (octets (opaque context 1)
          (opaque (apply #'octets (mapcar (lambda (c) (octets (opaque c 3) (opaque (make-octets 0) 2)))
                                          certificates))
                  3)))

(defun read-certificate-message (body)
  "§4.4.2: (values CERTIFICATES CONTEXT), each certificate its DER."
  (let ((r (tls-reader body)))
    (let ((context (read-opaque r 1))
          (entries (read-list (read-opaque r 3)
                              (lambda (r) (prog1 (read-opaque r 3 :min 1) (read-opaque r 2))))))
      (expect-end r "a Certificate")
      (values entries context))))

(defun certificate-verify-content (transcript-hash &key (role :server))
  "§4.4.3: what a CertificateVerify signs: 64 spaces, the context string,
a zero octet, the transcript hash."
  (octets (make-octets 64 #x20)
          (map '(vector (unsigned-byte 8)) #'char-code
               (if (eq role :server) "TLS 1.3, server CertificateVerify" "TLS 1.3, client CertificateVerify"))
          (make-octets 1)
          transcript-hash))

(defun certificate-verify (scheme signature)
  (octets (uint scheme 2) (opaque signature 2)))

(defun read-certificate-verify (body)
  (let ((r (tls-reader body)))
    (prog1 (list :algorithm (read-uint r 2) :signature (read-opaque r 2))
      (expect-end r "a CertificateVerify"))))

;;; ── The key schedule (§7.1) ─────────────────────────────────────────

(defun sha256 (&rest parts)
  (ironclad:digest-sequence :sha256 (apply #'octets parts)))

(defun derive-secret (secret label messages)
  "§7.1: Derive-Secret(Secret, Label, Messages), MESSAGES the transcript's
octets so far."
  (hkdf-expand-label secret label (sha256 messages) 32))

(defstruct (key-schedule (:conc-name schedule-))
  "§7.1's secrets for one connection, as the handshake reaches them."
  early handshake master
  client-handshake server-handshake client-application server-application exporter resumption)

(defun early-secret (&optional (psk (make-octets 32)))
  "§7.1: HKDF-Extract(0, PSK), both 0 when there is no PSK: 32 zero octets."
  (hkdf-extract (make-octets 32) psk))

(defun handshake-secrets (schedule shared-secret transcript)
  "§7.1: from the (EC)DHE SHARED-SECRET, the handshake secret and both
handshake traffic secrets, TRANSCRIPT through the ServerHello."
  (let* ((early (or (schedule-early schedule) (setf (schedule-early schedule) (early-secret))))
         (handshake (hkdf-extract (derive-secret early "derived" (make-octets 0)) shared-secret)))
    (setf (schedule-handshake schedule) handshake
          (schedule-client-handshake schedule) (derive-secret handshake "c hs traffic" transcript)
          (schedule-server-handshake schedule) (derive-secret handshake "s hs traffic" transcript))
    schedule))

(defun application-secrets (schedule transcript)
  "§7.1: the master secret and the application traffic and exporter
secrets, TRANSCRIPT through the server Finished."
  (let ((master (hkdf-extract (derive-secret (schedule-handshake schedule) "derived" (make-octets 0))
                              (make-octets 32))))
    (setf (schedule-master schedule) master
          (schedule-client-application schedule) (derive-secret master "c ap traffic" transcript)
          (schedule-server-application schedule) (derive-secret master "s ap traffic" transcript)
          (schedule-exporter schedule) (derive-secret master "exp master" transcript))
    schedule))

(defun finished-verify-data (base-key transcript)
  "§4.4.4: HMAC(finished_key, Transcript-Hash), finished_key
HKDF-Expand-Label(BaseKey, \"finished\", \"\", 32)."
  (hmac (hkdf-expand-label base-key "finished" (make-octets 0) 32) (sha256 transcript)))

;;; ── X25519 (§7.4.2's, as RFC 7748 defines it) ───────────────────────

(defun x25519 (scalar u)
  "The X25519 function of SCALAR and the u-coordinate U, both 32 octets."
  (ironclad:diffie-hellman (ironclad:make-private-key :curve25519 :x scalar :y (make-octets 32))
                           (ironclad:make-public-key :curve25519 :y u)))

(defun x25519-public-key (private-key)
  "PRIVATE-KEY's public key: X25519 of it and the base point u = 9."
  (x25519 private-key (octets (make-octets 1 9) (make-octets 31))))

(defun x25519-shared-secret (private-key peer-public-key)
  "§7.4.2: the shared secret, refused (illegal_parameter) when it is all
zero octets, as a small-order point makes it."
  (let ((shared (x25519 private-key peer-public-key)))
    (when (every #'zerop shared) (tls-alert "illegal_parameter" "an all-zero X25519 shared secret (§7.4.2)"))
    shared))

(defun random-octets (n)
  "N octets from the operating system's generator: ironclad's :OS PRNG, which
reads /dev/urandom under a lock of its own (CryptGenRandom on Windows), so any
endpoint or session thread may draw. They are key material or must not be
guessed: X25519 and ECDSA private keys, the hellos' randoms (RFC 8446 §4.1.2),
connection IDs (RFC 9000 §5.1), stateless-reset keys (RFC 9000 §10.3). Until
internal record of 2026-12-20 (intel-i79's finding) they came from CL:RANDOM on one shared state,
*TLS-RANDOM*: a Mersenne Twister, whose state its outputs give away (the
hellos' randoms are sent in the clear), drawn unlocked by every thread."
  (ironclad:random-data n))

(defun random-below (limit)
  "An integer in [0, LIMIT) from RANDOM-OCTETS's generator, for the arbitrary
values the protocols leave to the sender: a Version Negotiation packet's unused
bits, HTTP/3's reserved setting (their callers cite where). No secret, but
drawn on endpoint and session threads, so from no shared Lisp random state
(CL:*RANDOM-STATE* was one)."
  (ironclad:strong-random limit))

;;; ── ECDSA P-256 (§4.2.3's ecdsa_secp256r1_sha256) ───────────────────

(defun der-integer (n)
  (let* ((bytes (integer-octets n (max 1 (ceiling (integer-length n) 8))))
         (bytes (if (logbitp 7 (aref bytes 0)) (octets (make-octets 1) bytes) bytes)))
    (octets (make-octets 1 2) (der-length (length bytes)) bytes)))

(defun der-length (n)
  (if (< n 128)
      (make-octets 1 n)
      (let ((bytes (integer-octets n (ceiling (integer-length n) 8))))
        (octets (make-octets 1 (logior #x80 (length bytes))) bytes))))

(defun ecdsa-signature-der (r s)
  "§4.2.3: an ECDSA signature as its DER ECDSA-Sig-Value, SEQUENCE of R
and S."
  (let ((body (octets (der-integer r) (der-integer s))))
    (octets (make-octets 1 #x30) (der-length (length body)) body)))

(defun ecdsa-signature-integers (der)
  "R and S of a DER ECDSA-Sig-Value, or NIL when it is not one, exactly:
no octets over, minimal lengths and integers, positive."
  (ignore-errors
   (let ((at 0))
     (labels ((octet () (prog1 (aref der at) (incf at)))
              (len ()
                (let ((first (octet)))
                  (cond ((< first 128) first)
                        ((member first '(#x81 #x82))
                         (let ((n 0))
                           (dotimes (i (- first #x80) n) (setf n (+ (* n 256) (octet))))
                           (when (< n (if (= first #x81) 128 256)) (error "not minimal"))
                           n))
                        (t (error "length"))))))
       (unless (= (octet) #x30) (error "not a sequence"))
       (let ((end (+ (len) at)))
         (unless (= end (length der)) (error "length"))
         (flet ((int ()
                  (unless (= (octet) 2) (error "not an integer"))
                  (let* ((n (len)) (start at))
                    (when (or (zerop n) (> (+ at n) end)) (error "length"))
                    (when (and (> n 1) (zerop (aref der at)) (not (logbitp 7 (aref der (1+ at)))))
                      (error "not minimal"))
                    (when (logbitp 7 (aref der at)) (error "negative"))
                    (setf at (+ at n))
                    (octets-integer der :start start :end at))))
           (let ((r (int)) (s (int)))
             (unless (= at end) (error "octets over"))
             (values r s))))))))

(defun ecdsa-p256-sign (private-key message)
  "MESSAGE signed with the P-256 PRIVATE-KEY (32 octets) over its SHA-256,
as DER."
  (let* ((key (ironclad:make-private-key :secp256r1 :x private-key :y (ecdsa-p256-public-key private-key)))
         (signature (ironclad:sign-message key (sha256 message))))
    (ecdsa-signature-der (octets-integer signature :end 32) (octets-integer signature :start 32))))

(defun ecdsa-p256-verify (public-key message der)
  "Does DER sign MESSAGE's SHA-256 under the P-256 PUBLIC-KEY (the
uncompressed point, 65 octets)?"
  (multiple-value-bind (r s) (ecdsa-signature-integers der)
    (and r (< 0 r ironclad::+secp256r1-l+) (< 0 s ironclad::+secp256r1-l+)
         (ignore-errors
          (ironclad:verify-signature (ironclad:make-public-key :secp256r1 :y public-key)
                                     (sha256 message)
                                     (octets (integer-octets r 32) (integer-octets s 32)))))))

(defun ecdsa-p256-public-key (private-key)
  "The uncompressed point of the P-256 PRIVATE-KEY."
  (ironclad::ec-encode-point (ironclad::ec-scalar-mult ironclad::+secp256r1-g+ (octets-integer private-key))))

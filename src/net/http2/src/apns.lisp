;;;; http2/src/apns.lisp — what a provider sends Apple's push service, without
;;;; I/O: its token, a JWT (RFC 7519) signed with ES256 (RFC 7518 §3.4,
;;;; RFC 7515's compact serialization) by the team's .p8 key, refreshed as
;;;; APNs asks (no more than once in twenty minutes, never older than an
;;;; hour); and a notification's fields. Sending it is link.lisp's
;;;; APNS-PUSH, over an HTTP/2 connection to api.push.apple.com (or
;;;; api.sandbox.push.apple.com for a development build's device tokens).

(in-package #:cl-selvedge-http2)

(defparameter +base64url+ "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  "Base64url's alphabet (RFC 7515 §2: RFC 4648's URL-safe one), its padding left off.")

(defun base64url-encode (octets)
  "OCTETS in Base64url without padding (RFC 7515 §2)."
  (with-output-to-string (out)
    (loop for i from 0 below (length octets) by 3
          do (let* ((n (min 3 (- (length octets) i)))
                    (group (loop for j below 3 sum (ash (if (< j n) (aref octets (+ i j)) 0) (* 8 (- 2 j))))))
               (loop for k below (1+ n)
                     do (write-char (char +base64url+ (ldb (byte 6 (* 6 (- 3 k))) group)) out))))))

(defun base64url-decode (text)
  "The octets TEXT encodes in Base64url without padding (RFC 7515 §2); white
space ignored, any other character not of the alphabet an error."
  (let ((bits 0) (count 0)
        (out (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for c across text
          unless (member c '(#\Space #\Newline #\Return #\Tab))
            do (let ((v (or (position c +base64url+) (error "~s is not Base64url." c))))
                 (setf bits (logior (ash bits 6) v))
                 (incf count 6)
                 (when (>= count 8)
                   (decf count 8)
                   (vector-push-extend (ldb (byte 8 count) bits) out)
                   (setf bits (ldb (byte count 0) bits)))))
    (coerce out 'octets)))

(defun es256-sign (private-key input)
  "RFC 7518 §3.4: INPUT signed with ECDSA on P-256 and SHA-256 by
PRIVATE-KEY, the signature R and S each as 32 octets, R || S (not DER)."
  (multiple-value-bind (r s) (q::ecdsa-signature-integers (q:ecdsa-p256-sign private-key input))
    (octets (q:integer-octets r 32) (q:integer-octets s 32))))

(defun es256-verify (point input signature)
  "RFC 7518 §3.4: does SIGNATURE, R || S of 64 octets, sign INPUT under the
P-256 public key POINT (uncompressed)? Any other length is a no."
  (and (= (length signature) 64)
       (q::ecdsa-verify :secp256r1 point input
                        (q::ecdsa-signature-der (q:octets-integer signature :start 0 :end 32)
                                                (q:octets-integer signature :start 32 :end 64))
                        :sha256)))

(defun jwt-es256 (header payload private-key)
  "RFC 7519 §7.1, RFC 7515 §7.1: the JWT whose JOSE header and claims are
the JSON texts HEADER and PAYLOAD, in the compact serialization, signed
ES256 by PRIVATE-KEY: BASE64URL(header) . BASE64URL(payload) .
BASE64URL(signature)."
  (let ((input (format nil "~a.~a" (base64url-encode (sb-ext:string-to-octets header :external-format :utf-8))
                       (base64url-encode (sb-ext:string-to-octets payload :external-format :utf-8)))))
    (format nil "~a.~a" input (base64url-encode (es256-sign private-key (string-octets input))))))

(defstruct (apns-provider (:constructor %make-apns-provider))
  "A provider's credentials for token authentication: the team's ID, the
key's ID and its P-256 private key (the .p8 file's); the token last made
and when (universal time), reused until TOKEN-LIFETIME seconds old."
  team-id key-id key
  (token nil) (issued nil)
  (token-lifetime 3000))

(defun make-apns-provider (team-id key-id key)
  "A provider for TEAM-ID with the key KEY-ID: KEY its 32-octet P-256 scalar,
or the path of its .p8 file (PKCS #8 PEM, as Apple hands it out)."
  (%make-apns-provider :team-id team-id :key-id key-id
                       :key (if (or (stringp key) (pathnamep key)) (q::read-p256-private-key key) key)))

(defun provider-token (provider &key (now (get-universal-time)))
  "PROVIDER's token: a JWT, header {\"alg\":\"ES256\",\"kid\":KEY-ID},
claims {\"iss\":TEAM-ID,\"iat\":seconds since 1970}, the one last made
while it is younger than the provider's lifetime (APNs refuses tokens
renewed more often than every twenty minutes, and older than an hour)."
  (when (or (null (apns-provider-token provider))
            (>= (- now (apns-provider-issued provider)) (apns-provider-token-lifetime provider)))
    (setf (apns-provider-issued provider) now
          (apns-provider-token provider)
          (jwt-es256 (format nil "{\"alg\":\"ES256\",\"kid\":\"~a\"}" (apns-provider-key-id provider))
                     (format nil "{\"iss\":\"~a\",\"iat\":~d}" (apns-provider-team-id provider)
                             (- now (encode-universal-time 0 0 0 1 1 1970 0)))
                     (apns-provider-key provider))))
  (apns-provider-token provider))

(defun apns-fields (provider topic &key (push-type "alert") priority expiration collapse-id id)
  "A notification's request fields for APNs: the provider's token as a
bearer authorization, the TOPIC (the app's bundle ID), the push type
(alert, background, ...), and when given its priority (10 now, 5 when it
suits the device), expiration (seconds since 1970; 0 not stored),
collapse ID and UUID."
  (append (list (cons "authorization" (format nil "bearer ~a" (provider-token provider)))
                (cons "apns-topic" topic)
                (cons "apns-push-type" push-type))
          (and priority (list (cons "apns-priority" (princ-to-string priority))))
          (and expiration (list (cons "apns-expiration" (princ-to-string expiration))))
          (and collapse-id (list (cons "apns-collapse-id" collapse-id)))
          (and id (list (cons "apns-id" id)))))

(defun apns-reason (body)
  "The \"reason\" APNs gives in the JSON BODY of a refusal
({\"reason\":\"BadDeviceToken\"}), or NIL."
  (let* ((text (if (stringp body) body (octets-string body)))
         (key (search "\"reason\":\"" text)))
    (and key
         (let ((start (+ key (length "\"reason\":\""))))
           (subseq text start (position #\" text :start start))))))

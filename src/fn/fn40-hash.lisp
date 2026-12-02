;;;; fn40-hash.lisp — spec:fn-40#func-hash “fn:hash”.
;;;;
;;;; WHICH DRAFT. specs/functions-and-operators-40.xml, the QT4 CG Editor's
;;;; Draft of 15 September 2026.
;;;;
;;;; THE DIGESTS ARE IRONCLAD'S, the library the repository already uses
;;;; for SPARQL's hash builtins (src/sparql/builtins.lisp); it became a
;;;; dependency of this system on 2026-10-12 for this function — all but
;;;; BLAKE3.
;;;;
;;;; BLAKE3 IS THIS REPOSITORY'S OWN. `Conforming implementations must
;;;; support' MD5, SHA-1, SHA-256, BLAKE3 and CRC-32, and ironclad has no
;;;; BLAKE3. Until 2026-10-19 asking for it raised err:FOHA0001 (David's
;;;; decision of 2026-10-12); David's of 2026-10-19 replaced that: implement
;;;; it in the repository, no hash library, with oracles for the tests and a
;;;; cross-check at the highest safety. blake3.lisp is the production
;;;; hasher; blake3-reference.lisp, written apart from it, recomputes every
;;;; BLAKE3 result when *SAFETY* is 3 (%HASH-BLAKE3).

(in-package #:cl-xml-vocabularies/fn)

(defparameter +hash-algorithms+
  '(("MD5" . :md5) ("SHA-1" . :sha1) ("SHA-256" . :sha256) ("BLAKE3" . :blake3)
    ("CRC-32" . :crc32))
  "The effective $algorithm values this engine supports — the five
   spec:fn-40#func-hash “fn:hash” requires — each with ironclad's name for the digest, or :BLAKE3,
   which is this repository's own (%HASH-BLAKE3).")

(define-condition blake3-cross-check-failure (error)
  ((production :initarg :production :reader blake3-cross-check-production)
   (reference :initarg :reference :reader blake3-cross-check-reference))
  (:report (lambda (c s)
             (format s "internal error: fn:hash's BLAKE3 digest ~a (blake3.lisp) differs from ~
                        the reference implementation's ~a (blake3-reference.lisp), at *SAFETY* 3"
                     (%hex-octets (blake3-cross-check-production c))
                     (%hex-octets (blake3-cross-check-reference c)))))
  (:documentation "An engine-defined internal error: the production BLAKE3 hasher and
   the reference disagree. Never an XPath error code — it is a defect in this
   engine, not in the query."))

(defun %hex-octets (octets)
  (format nil "~(~{~2,'0x~}~)" (coerce octets 'list)))

(defun %safety ()
  "The engine's *SAFETY* (0-3, default 1), through its one reader,
   NAV:CURRENT-SAFETY (src/dom/sink.lisp; integration of PR #41,
   2026-10-19). The by-name read this replaced signalled when the eval
   package was absent."
  (cl-xml-vocabularies/dom:current-safety))

(defun %hash-blake3 (octets)
  "BLAKE3 of OCTETS by the production hasher. At *SAFETY* 3 the reference
   implementation recomputes it, and a difference is the internal error
   BLAKE3-CROSS-CHECK-FAILURE naming both digests (David, 2026-10-19: `an
   oracle or 2 for tests and maybe even when safety is set at the highest
   level')."
  (let ((digest (cl-xml-vocabularies/blake3:blake3 octets)))
    (when (>= (%safety) 3)
      (let ((reference (cl-xml-vocabularies/blake3-reference:reference-blake3 octets)))
        (unless (equalp digest reference)
          (error 'blake3-cross-check-failure :production digest :reference reference))))
    digest))

(defun %hash-octets (value)
  "VALUE as fn:hash's input octets (spec:fn-40#func-hash “fn:hash”): `If $value is an
   instance of xs:string, it is converted to a sequence of octets on the
   basis of UTF-8 encoding. If $value is an instance of xs:base64Binary or
   xs:hexBinary, it is converted to a sequence of octets.' An untyped
   value is a string by the coercion rules."
  (let ((item (xt:unwrap value)))
    (cond ((or (xt:hex-binary-p value) (xt:base64-binary-p value))
           (xt:binary-octets value))
          ((stringp item)
           (babel:string-to-octets item :encoding :utf-8))
          (t (coded-error "err:XPTY0004 — fn:hash: the value is not a string, xs:hexBinary or xs:base64Binary: ~s"
                    value)))))

(defun %hash-algorithm (algorithm)
  "ironclad's digest for $algorithm, whose `effective value … is the value
   of the expression fn:upper-case(fn:normalize-space($algorithm))';
   err:FOHA0001 `if the effective value of $algorithm is not one of the
   values supported by the implementation'."
  (let* ((effective (string-upcase (fn:|normalize-space| (if algorithm (to-xpath-string algorithm) "MD5"))))
         (found (cdr (assoc effective +hash-algorithms+ :test #'string=))))
    (cond (found)
          (t (error "err:FOHA0001 — fn:hash: the algorithm ~s is not supported (~{~a~^, ~})"
                    effective (mapcar #'car +hash-algorithms+))))))

(defun fn:|hash| (value &optional algorithm options)
  "fn:hash($value as (xs:string | xs:hexBinary | xs:base64Binary)?,
   $algorithm as xs:string? := \"MD5\", $options as map(*)? := {})
   as xs:hexBinary?  (spec:fn-40#func-hash “fn:hash”)

   `If $value is the empty sequence, the function returns the empty
   sequence.' Otherwise `the octets returned by passing $value as an octet
   sequence through the selected algorithm', as xs:hexBinary; `The process
   is followed even if the input octet sequence is empty.' CRC-32 is `a
   4-octet xs:hexBinary value representing this integer in big-endian
   order'. The draft defines no option, and none is read: any string key
   is undescribed, XPTY0004 under spec:fn-40#options “Options” (%OPTIONS-MAP-40, X45a).
   BLAKE3 is this repository's own hasher (%HASH-BLAKE3)."
  (%options-map-40 options "hash" "fn:hash")
  (let ((item (if (and (consp value) (null (cdr value))) (car value) value))
        (options (if (and (consp options) (null (cdr options))) (car options) options)))
    (when (consp item)
      (coded-error "err:XPTY0004 — fn:hash: the value is a sequence of ~d items" (length item)))
    (when (and options (not (xm:xdm-map-p options)))
      (coded-error "err:XPTY0004 — fn:hash: the options are not a map: ~s" options))
    (let ((digest (%hash-algorithm (if (and (consp algorithm) (null (cdr algorithm))) (car algorithm) algorithm))))
      (when item
        (let ((octets (coerce (%hash-octets item) '(simple-array (unsigned-byte 8) (*)))))
          (xt:make-hex-binary
           (coerce (if (eq digest :blake3)
                       (%hash-blake3 octets)
                       (ironclad:digest-sequence digest octets))
                   '(simple-array (unsigned-byte 8) (*)))))))))

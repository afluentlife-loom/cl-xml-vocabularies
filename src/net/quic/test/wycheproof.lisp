;;;; quic/test/wycheproof.lisp — Wycheproof's test vectors (C2SP/wycheproof,
;;;; Apache 2.0, pinned at the commit specs/wycheproof/COMMIT names): where
;;;; the RFCs show the primitives working, Wycheproof also tries to break
;;;; them, with tags and ciphertexts altered and lengths at the edges.
;;;;
;;;; Read with cl-xml-vocabularies' XPath 3.1 (parse-json, maps and arrays),
;;;; only the cases with the parameters QUIC uses: AES-GCM with 128-bit keys,
;;;; ChaCha20-Poly1305, both with 96-bit nonces and 128-bit tags (RFC 9001
;;;; §5.3); HKDF with SHA-256. A valid case must seal to its ciphertext and
;;;; tag and open to its message; an invalid one must be refused; an
;;;; acceptable one may be either.

(in-package #:cl-selvedge-quic-test)

(defun wycheproof-file (name)
  (merge-pathnames (format nil "wycheproof/~a" name) *specs*))

(defun wycheproof-cases (name groups fields)
  "The tests of the Wycheproof file NAME in the groups GROUPS (an XPath
predicate over a group's map) as lists of strings, FIELDS of each in order
(each a string or number in the JSON)."
  (let ((rows (xpath (format nil "for $g in parse-json(unparsed-text('~a'))?testGroups?*[~a],
                                      $t in $g?tests?*
                                  return string-join((~{~a~^, ~}), '|')"
                             (file-uri (wycheproof-file name)) groups
                             (mapcar (lambda (f) (format nil "string($t?~a)" f)) fields))
                     nil)))
    (mapcar (lambda (row) (uiop:split-string row :separator '(#\|)))
            (if (listp rows) rows (list rows)))))

(defun check-wycheproof-aead (name aead groups)
  (let ((valid 0) (invalid 0) (acceptable 0) (failures '()))
    (dolist (case (wycheproof-cases name groups '("tcId" "result" "key" "iv" "aad" "msg" "ct" "tag")))
      (destructuring-bind (id result key iv aad msg ct tag) case
        (let* ((key (hex-octets key)) (iv (hex-octets iv)) (aad (hex-octets aad)) (msg (hex-octets msg))
               (sealed (octets (hex-octets ct) (hex-octets tag)))
               (opened (ignore-errors (aead-open aead key iv aad sealed))))
          (cond ((string= result "valid")
                 (incf valid)
                 (unless (and (equalp (aead-seal aead key iv aad msg) sealed) (equalp opened msg))
                   (push id failures)))
                ((string= result "invalid")
                 (incf invalid)
                 (when opened (push id failures)))
                (t (incf acceptable))))))
    (check (format nil "Wycheproof ~a: ~d valid cases sealed and opened, ~d invalid refused (~d acceptable)"
                   name valid invalid acceptable)
           '() (nreverse failures))))

(defun check-wycheproof-hkdf ()
  (let ((valid 0) (invalid 0) (failures '()))
    (dolist (case (wycheproof-cases "hkdf_sha256_test.json" "true()" '("tcId" "result" "ikm" "salt" "info" "size" "okm")))
      (destructuring-bind (id result ikm salt info size okm) case
        (let ((got (ignore-errors (hkdf-expand (hkdf-extract (hex-octets salt) (hex-octets ikm))
                                               (hex-octets info) (parse-integer size)))))
          (cond ((string= result "valid")
                 (incf valid)
                 (unless (equalp got (hex-octets okm)) (push id failures)))
                (t (incf invalid)
                   (when got (push id failures)))))))
    (check (format nil "Wycheproof HKDF-SHA-256: ~d valid cases derived, ~d invalid refused" valid invalid)
           '() (nreverse failures))))

(defun check-wycheproof ()
  (check-wycheproof-aead "aes_gcm_test.json" :aes-128-gcm "?keySize = 128 and ?ivSize = 96 and ?tagSize = 128")
  (check-wycheproof-aead "chacha20_poly1305_test.json" :chacha20-poly1305 "?keySize = 256 and ?ivSize = 96 and ?tagSize = 128")
  (check-wycheproof-hkdf))

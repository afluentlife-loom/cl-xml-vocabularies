; PLANTED, MUST FAIL TO CERTIFY: the round trip with the surrogates not
; excluded. ENCODE-SCALAR-WELL-FORMED (roundtrip.lisp) holds for scalar
; values; here it is claimed for every code point, and D800 to DFFF encode
; to octets Table 3-7 does not allow.
(in-package "ACL2")
(include-book "../roundtrip")
(defthm wrong-surrogate-roundtrip
  (implies (and (natp v) (< v #x110000))
           (wf-char-p (encode-scalar v)))
  :hints (("Goal" :do-not-induct t)))

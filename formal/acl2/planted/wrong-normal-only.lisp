; PLANTED, MUST FAIL TO CERTIFY: the model is plain (rne r 53) everywhere.
; False below the least normal, where the engine clamps the exponent and
; rounds to a coarser grid (RTL's DRND); the prover must not accept it.
(in-package "RTL")
(include-book "../rounding")
(defthm wrong-normal-only
  (implies (and (rationalp r) (< 0 r) (rationalp (rtf-value r t)))
           (equal (rtf-value r t) (rne r 53))))

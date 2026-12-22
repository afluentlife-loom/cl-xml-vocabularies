; PLANTED, MUST FAIL TO CERTIFY: a tie rounded away from zero.
; 1 + 2^-53 lies halfway between 1 and 1 + 2^-52; ties go to the even
; significand, so the model gives 1, and this claim is false.
(in-package "RTL")
(include-book "../rounding")
(defthm wrong-tie-away
  (equal (rtf-value (+ 1 (expt 2 -53)) t) (+ 1 (expt 2 -52))))

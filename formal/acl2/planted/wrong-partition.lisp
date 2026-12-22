; PLANTED, MUST FAIL TO CERTIFY: the partition with the infinity case not
; excluded, stated at the counterexample (a decimal of 10^39 and xs:float
; INF).  The model says they are equal and their keys are apart.
(in-package "RTL")
(include-book "../keys")
(defthm wrong-partition-at-the-edge
  (implies (and (num-p a) (num-p b) (num-eq a b)
                (equal a (list :dec (expt 10 39))) (equal b (list :flt :+inf)))
           (share-key a b)))

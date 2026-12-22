; PLANTED, MUST FAIL TO CERTIFY: the reverse reader always answers. TWO-DOORS
; (twodoor.lisp) says it answers exactly when the forward unit before I is
; well-formed, and abstains otherwise; a lone 80 is no well-formed unit.
(in-package "ACL2")
(include-book "../twodoor")
(defthm wrong-reverse-answers
  (implies (and (byte-listp buf) (natp floor) (natp i) (< floor i) (<= i (len buf)))
           (mv-nth 1 (utf8-char-before buf i floor)))
  :hints (("Goal" :do-not-induct t)))

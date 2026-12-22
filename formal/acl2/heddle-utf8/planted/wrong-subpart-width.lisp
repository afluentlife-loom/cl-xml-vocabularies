; PLANTED, MUST FAIL TO CERTIFY: every U+FFFD the decoder reads one octet
; wide, as if each octet of an ill-formed sequence were replaced on its own.
; 3.9.6's practice replaces a maximal subpart (D93b) with one U+FFFD, and
; E1 80 is one subpart two octets wide.
(in-package "ACL2")
(include-book "../forward")
(defthm wrong-subpart-width
  (implies (and (byte-listp buf) (natp i) (natp end) (< i end) (<= end (len buf))
                (equal (mv-nth 0 (utf8-decode buf i end)) #xFFFD))
           (equal (mv-nth 1 (utf8-decode buf i end)) 1))
  :hints (("Goal" :do-not-induct t)))

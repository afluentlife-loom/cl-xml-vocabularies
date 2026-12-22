; formal/acl2/heddle-utf8/readings.lisp — each of heddle's forward
; readings over a range is the specification's conversion (H1, whole range).
;
;   DECODE-UTF8-INTO-SPEC    %DECODE-UTF8-INTO's characters
;   DECODE-UTF8-OCTETS-SPEC  %DECODE-UTF8-OCTETS's (its ASCII fast path)
;   UTF8-STRING-SPEC         %UTF8-STRING's (two passes, the second reading
;                            as many characters as the first counted)
; each equal to the codes of CONVERT, 3.9.6's conversion, of the octets.

(in-package "ACL2")

(include-book "forward")

(defthm utf8-decode-ascii
  (implies (and (natp i) (natp end) (< i end) (< (octet buf i) #x80))
           (equal (utf8-decode buf i end) (mv (octet buf i) 1))))

(defthm utf8-width-ascii
  (implies (and (natp i) (natp end) (< i end) (< (octet buf i) #x80))
           (equal (utf8-width buf i end) 1))
  :hints (("Goal" :use (utf8-decode-ascii mv-nth-1-utf8-decode)
           :in-theory (disable utf8-decode-ascii mv-nth-1-utf8-decode utf8-decode))))

(in-theory (disable octet))

(defthm decode-utf8-into-is-reading
  (equal (decode-utf8-into buf i end)
         (strip-cars (utf8-reading buf i end)))
  :hints (("Goal" :in-theory (disable utf8-decode))))

(defthm decode-utf8-octets-is-reading
  (equal (decode-utf8-octets buf i end)
         (strip-cars (utf8-reading buf i end)))
  :hints (("Goal" :in-theory (disable utf8-decode))))

(defthm utf8-string-count-is-len
  (implies (natp n)
           (equal (utf8-string-count buf i end n)
                  (+ n (len (utf8-reading buf i end)))))
  :hints (("Goal" :in-theory (disable utf8-decode)
           :induct (utf8-string-count buf i end n))))

(defthm utf8-string-fill-is-reading
  (implies (and (natp k) (<= k (len (utf8-reading buf i end))))
           (equal (utf8-string-fill buf i end k)
                  (take k (strip-cars (utf8-reading buf i end)))))
  :hints (("Goal" :in-theory (e/d (take) (utf8-decode))
           :induct (utf8-string-fill buf i end k)
           :expand ((utf8-reading buf i end)))))

(defthm take-len-strip-cars
  (equal (take (len x) (strip-cars x)) (strip-cars x))
  :hints (("Goal" :in-theory (enable take))))

(defthm utf8-string-is-reading
  (equal (utf8-string buf start end)
         (strip-cars (utf8-reading buf start end))))

; ------------------------------------------------------------- the claims

(defthm decode-utf8-into-spec
  (implies (and (byte-listp buf) (natp i) (natp end) (<= end (len buf)))
           (equal (decode-utf8-into buf i end)
                  (strip-cars (convert (bytes-from buf i end))))))

(defthm decode-utf8-octets-spec
  (implies (and (byte-listp buf) (natp i) (natp end) (<= end (len buf)))
           (equal (decode-utf8-octets buf i end)
                  (strip-cars (convert (bytes-from buf i end))))))

(defthm utf8-string-spec
  (implies (and (byte-listp buf) (natp start) (natp end) (<= end (len buf)))
           (equal (utf8-string buf start end)
                  (strip-cars (convert (bytes-from buf start end))))))

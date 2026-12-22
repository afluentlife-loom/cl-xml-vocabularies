; formal/acl2/heddle-utf8/count.lisp — %UTF8-CHAR-COUNT and
; %UTF8-OCTET-AFTER are inverse on character boundaries (H4).
;
;   OCTET-AFTER-OF-COUNT   for a place FROM the forward reading from START
;                          stops at, the octet after the count of characters
;                          before FROM is FROM.
;   COUNT-OF-OCTET-AFTER   for N at most the number of characters, the
;                          count before the octet after N characters is N.
;   OCTET-AFTER-OF-COUNT-ROUNDS-UP   for any FROM in [START, END]: the
;                          octet after the count is a boundary at or after
;                          FROM, and the unit before it starts before FROM —
;                          the next boundary at or after FROM.

(in-package "ACL2")

(include-book "twodoor")

(local (include-book "arithmetic/top-with-meta" :dir :system))

(in-theory (disable utf8-decode))

(defun chars-before (buf i from end)
  (declare (xargs :measure (nfix (- end i))
                  :hints (("Goal" :in-theory (union-theories
                                              '(o-p o-finp nfix natp)
                                              (theory 'minimal-theory))
                           :use ((:instance utf8-width-measure))))))
  (if (and (natp i) (natp end) (< i from) (< i end))
      (+ 1 (chars-before buf (+ i (utf8-width buf i end)) from end))
    0))

(defthm char-count-loop-is-chars-before
  (implies (natp n)
           (equal (utf8-char-count-loop buf i from end n)
                  (+ n (chars-before buf i from end)))))

(defthm utf8-char-count-is-chars-before
  (equal (utf8-char-count buf start from end)
         (chars-before buf start from end)))

(defthm char-count-loop-natp
  (implies (natp n) (natp (utf8-char-count-loop buf i from end n)))
  :rule-classes :type-prescription)

(defthm octet-after-at-least
  (implies (natp i) (<= i (utf8-octet-after buf i end n)))
  :rule-classes :linear)

(defthm octet-after-of-count
  (implies (and (natp start) (natp from) (natp end) (<= from end)
                (boundaryp buf start end from))
           (equal (utf8-octet-after buf start end (utf8-char-count buf start from end))
                  from))
  :hints (("Goal" :induct (boundaryp buf start end from))))

(defthm count-of-octet-after
  (implies (and (natp start) (natp end) (natp n)
                (<= n (len (utf8-reading buf start end))))
           (equal (utf8-char-count buf start (utf8-octet-after buf start end n) end)
                  n))
  :hints (("Goal" :induct (utf8-octet-after buf start end n)
           :expand ((utf8-reading buf start end)))))

(defthm unit-before-step
  (implies (and (natp start) (natp end) (< start end)
                (< (+ start (utf8-width buf start end)) q))
           (equal (unit-before buf start end q)
                  (unit-before buf (+ start (utf8-width buf start end)) end q))))

(defthm unit-before-first
  (implies (and (natp start) (natp end) (< start end))
           (equal (unit-before buf start end (+ start (utf8-width buf start end)))
                  start)))

(defthm chars-before-at-or-past
  (implies (not (< i from))
           (equal (chars-before buf i from end) 0)))

(defthm octet-after-zero
  (equal (utf8-octet-after buf i end 0) i))

(defthm unit-before-below-from
  (implies (and (natp start) (natp end) (< start end) (< start from)
                (<= (+ start (utf8-width buf start end)) q)
                (implies (< (+ start (utf8-width buf start end)) q)
                         (< (unit-before buf (+ start (utf8-width buf start end)) end q)
                            from)))
           (< (unit-before buf start end q) from))
  :hints (("Goal" :cases ((equal q (+ start (utf8-width buf start end))))
           :in-theory (disable unit-before))))

(defthm octet-after-of-count-rounds-up
  (implies (and (natp start) (natp from) (natp end) (<= start from) (<= from end))
           (let ((q (utf8-octet-after buf start end (utf8-char-count buf start from end))))
             (and (boundaryp buf start end q)
                  (<= from q)
                  (implies (< start q)
                           (< (unit-before buf start end q) from)))))
  :hints (("Goal" :induct (chars-before buf start from end)
           :in-theory (disable unit-before))))

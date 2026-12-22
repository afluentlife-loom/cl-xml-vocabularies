; formal/acl2/heddle-utf8/table.lisp — facts about the SPECIFICATION alone
; (spec.lisp), used by the theorems about the model: D93a and D93b restated
; as conditions on the first octets, and Table 3-7 for one to four given
; octets as interval conditions — each proved from the table as data.
; Nothing here mentions heddle's decoder.

(in-package "ACL2")

(include-book "spec")

; ------------------------------------------------------------- list facts

(defthm take-of-take
  (implies (and (natp k) (natp n) (<= k n))
           (equal (take k (take n l)) (take k l))))

(defthm nthcdr-of-take-same
  (implies (natp n) (equal (nthcdr n (take n l)) nil)))

(defthm len-of-take-here
  (equal (len (take n l)) (nfix n)))

(defthm consp-of-take-here
  (equal (consp (take n l)) (posp n))
  :hints (("Goal" :in-theory (enable take))))

(in-theory (disable take))

; ------------------------------------------------------------- D93a
; An offset is unconvertible (no well-formed sequence starts there) exactly
; when no row of Table 3-7 matches the octets there.

(defthm wf-char-len-when-char
  (implies (and (member j '(1 2 3 4)) (<= j (len l)) (wf-char-p (take j l)))
           (not (equal (wf-char-len l) 0)))
  :hints (("Goal" :in-theory (enable wf-char-len))))

(defthm wf-char-len-correct
  (implies (not (equal (wf-char-len l) 0))
           (and (wf-char-p (take (wf-char-len l) l))
                (<= 1 (wf-char-len l))))
  :hints (("Goal" :in-theory (enable wf-char-len))))

(defthm wf-char-p-len
  (implies (wf-char-p x)
           (and (<= 1 (len x)) (<= (len x) 4)))
  :hints (("Goal" :in-theory (enable wf-char-p)))
  :rule-classes :forward-chaining)

(defthm take-of-len-same
  (implies (and (true-listp x) (equal (len x) k))
           (equal (take k x) x))
  :hints (("Goal" :in-theory (enable take))))

(defthm nthcdr-of-len-same
  (implies (and (true-listp x) (equal (len x) k))
           (equal (nthcdr k x) nil)))

(defthm wf-seq-p-of-char
  (implies (and (true-listp x) (wf-char-p x))
           (wf-seq-p x))
  :hints (("Goal" :expand ((wf-seq-p x)) :do-not-induct t
           :cases ((equal (len x) 1) (equal (len x) 2)
                   (equal (len x) 3) (equal (len x) 4)))))

(defthm wf-seq-p-of-one-char
  (implies (wf-char-p (take k l))
           (wf-seq-p (take k l))))

(defthm some-wf-prefix-p-when-wf-seq
  (implies (and (posp m) (natp n) (<= m n) (<= m (len l)) (wf-seq-p (take m l)))
           (some-wf-prefix-p l n)))

(defthm wf-seq-prefix-has-char
  (implies (and (posp m) (<= m (len l)) (wf-seq-p (take m l)))
           (not (equal (wf-char-len l) 0)))
  :hints (("Goal" :expand ((wf-seq-p (take m l))) :do-not-induct t
           :use ((:instance wf-char-len-when-char (j 1))
                 (:instance wf-char-len-when-char (j 2))
                 (:instance wf-char-len-when-char (j 3))
                 (:instance wf-char-len-when-char (j 4)))
           :in-theory (disable wf-char-len-when-char))))

(defthm some-wf-prefix-has-char
  (implies (some-wf-prefix-p l n)
           (not (equal (wf-char-len l) 0))))

(defthm unconvertible-p-is-no-row
  (implies (consp l)
           (equal (unconvertible-p l)
                  (equal (wf-char-len l) 0)))
  :hints (("Goal" :in-theory (e/d (unconvertible-p) (wf-char-len-correct))
           :use (wf-char-len-correct
                 (:instance some-wf-prefix-p-when-wf-seq
                            (m (wf-char-len l)) (n (len l)))))))

; ------------------------------------------------------------- D93b

(defthm wf-prefix-p-at-most-4
  (implies (< 4 (len x)) (not (wf-prefix-p x)))
  :hints (("Goal" :in-theory (enable wf-prefix-p))))

(defthm longest-wf-prefix-step-past-4
  (implies (and (natp n) (< 4 n))
           (equal (longest-wf-prefix l n) (longest-wf-prefix l (1- n))))
  :hints (("Goal" :expand ((longest-wf-prefix l n)) :do-not-induct t
           :use ((:instance wf-prefix-p-at-most-4 (x (take n l)))))))

(defun down-to-4 (n)
  (if (and (natp n) (< 4 n)) (down-to-4 (1- n)) n))

(defthm longest-wf-prefix-past-4
  (implies (and (natp n) (< 4 n))
           (equal (longest-wf-prefix l n) (longest-wf-prefix l 4)))
  :hints (("Goal" :induct (down-to-4 n)
           :in-theory (disable longest-wf-prefix))))

(defthm maximal-subpart-len-is
  (equal (maximal-subpart-len l)
         (max 1 (longest-wf-prefix l (min (len l) 4))))
  :hints (("Goal" :in-theory (enable maximal-subpart-len)
           :cases ((< 4 (len l))))))

; ------------------------------------------------------------- the step

(defthm longest-wf-prefix-open-small
  (implies (and (natp n) (<= n 4))
           (equal (longest-wf-prefix l n)
                  (cond ((and (<= 4 n) (<= 4 (len l)) (wf-prefix-p (take 4 l))) 4)
                        ((and (<= 3 n) (<= 3 (len l)) (wf-prefix-p (take 3 l))) 3)
                        ((and (<= 2 n) (<= 2 (len l)) (wf-prefix-p (take 2 l))) 2)
                        ((and (<= 1 n) (<= 1 (len l)) (wf-prefix-p (take 1 l))) 1)
                        (t 0))))
  :hints (("Goal" :cases ((equal n 0) (equal n 1) (equal n 2) (equal n 3) (equal n 4))
           :expand ((longest-wf-prefix l n) (longest-wf-prefix l 3)
                    (longest-wf-prefix l 2) (longest-wf-prefix l 1)))))

(defthm maximal-subpart-len-open
  (equal (maximal-subpart-len l)
         (cond ((and (<= 4 (len l)) (wf-prefix-p (take 4 l))) 4)
               ((and (<= 3 (len l)) (wf-prefix-p (take 3 l))) 3)
               ((and (<= 2 (len l)) (wf-prefix-p (take 2 l))) 2)
               (t 1)))
  :hints (("Goal" :in-theory (disable longest-wf-prefix)
           :cases ((< 4 (len l)) (equal (len l) 4) (equal (len l) 3)
                   (equal (len l) 2) (equal (len l) 1) (equal (len l) 0)))))

(in-theory (disable maximal-subpart-len-is longest-wf-prefix-open-small))

; Table 3-7 for one to four given octets, as interval conditions: proved
; from the table (the rows as data), then used in place of it.

(defthm wf-char-p-1
  (equal (wf-char-p (list a))
         (and (natp a) (< a #x80)))
  :hints (("Goal" :in-theory (enable wf-char-p))))

(defthm wf-char-p-2
  (equal (wf-char-p (list a b))
         (and (natp a) (natp b)
              (<= #xC2 a) (<= a #xDF) (<= #x80 b) (<= b #xBF)))
  :hints (("Goal" :in-theory (enable wf-char-p))))

(defthm wf-char-p-3
  (equal (wf-char-p (list a b c))
         (and (natp a) (natp b) (natp c) (<= #x80 c) (<= c #xBF)
              (or (and (equal a #xE0) (<= #xA0 b) (<= b #xBF))
                  (and (<= #xE1 a) (<= a #xEC) (<= #x80 b) (<= b #xBF))
                  (and (equal a #xED) (<= #x80 b) (<= b #x9F))
                  (and (<= #xEE a) (<= a #xEF) (<= #x80 b) (<= b #xBF)))))
  :hints (("Goal" :in-theory (enable wf-char-p))))

(defthm wf-char-p-4
  (equal (wf-char-p (list a b c d))
         (and (natp a) (natp b) (natp c) (natp d)
              (<= #x80 c) (<= c #xBF) (<= #x80 d) (<= d #xBF)
              (or (and (equal a #xF0) (<= #x90 b) (<= b #xBF))
                  (and (<= #xF1 a) (<= a #xF3) (<= #x80 b) (<= b #xBF))
                  (and (equal a #xF4) (<= #x80 b) (<= b #x8F)))))
  :hints (("Goal" :in-theory (enable wf-char-p))))

(defthm wf-prefix-p-1
  (equal (wf-prefix-p (list a))
         (and (natp a) (or (<= a #x7F) (and (<= #xC2 a) (<= a #xF4)))))
  :hints (("Goal" :in-theory (enable wf-prefix-p))))

; Table 3-7's second-byte column: 80..BF but for four lead bytes (the
; entries the table shows in bold italic).
(defun second-lo (a)
  (declare (xargs :guard t))
  (cond ((equal a #xE0) #xA0) ((equal a #xF0) #x90) (t #x80)))

(defun second-hi (a)
  (declare (xargs :guard t))
  (cond ((equal a #xED) #x9F) ((equal a #xF4) #x8F) (t #xBF)))

; (Each proof splits on the lead byte first: proving the eight rows'
; disjunction equal to anything without that split is exponential.)
(defthm wf-prefix-p-2
  (equal (wf-prefix-p (list a b))
         (and (natp a) (natp b) (<= #xC2 a) (<= a #xF4)
              (<= (second-lo a) b) (<= b (second-hi a))))
  :hints (("Goal" :in-theory (enable wf-prefix-p)
           :cases ((not (natp a)) (< a #xC2) (<= a #xDF) (equal a #xE0) (<= a #xEC) (equal a #xED)
                   (<= a #xEF) (equal a #xF0) (<= a #xF3) (equal a #xF4)))))

(defthm wf-prefix-p-3
  (equal (wf-prefix-p (list a b c))
         (and (natp a) (natp b) (natp c) (<= #xE0 a) (<= a #xF4)
              (<= (second-lo a) b) (<= b (second-hi a))
              (<= #x80 c) (<= c #xBF)))
  :hints (("Goal" :in-theory (enable wf-prefix-p)
           :cases ((not (natp a)) (< a #xC2) (<= a #xDF) (equal a #xE0) (<= a #xEC) (equal a #xED)
                   (<= a #xEF) (equal a #xF0) (<= a #xF3) (equal a #xF4)))))

(defthm wf-prefix-p-4
  (equal (wf-prefix-p (list a b c d))
         (wf-char-p (list a b c d)))
  :hints (("Goal" :in-theory (enable wf-prefix-p wf-char-p))))

(defthm take-of-list*
  (and (equal (take 1 (cons a x)) (list a))
       (equal (take 2 (list* a b x)) (list a b))
       (equal (take 3 (list* a b c x)) (list a b c))
       (equal (take 4 (list* a b c d x)) (list a b c d)))
  :hints (("Goal" :in-theory (enable take))))


; formal/acl2/heddle-utf8/twodoor.lisp — the forward reading's boundaries,
; and THE TWO-DOOR PROPERTY (H3): %UTF8-CHAR-BEFORE against the forward
; reading.
;
;   BOUNDARYP F END P      the forward reading of BUF from F (to END) stops
;                          at P (P is F, or where a step from a boundary
;                          lands).
;   NON-CONTINUATION-IS-BOUNDARY   every octet that is not a continuation
;                          octet (80..BF) begins a forward unit, wherever
;                          ill-formed octets stand around it.
;   CHAR-BEFORE-SOUND      where the reverse reading answers (CODE, J): J is
;                          a forward boundary from FLOOR, the octets [J, I)
;                          are a row of Table 3-7, and the forward step from
;                          J (to any END at or past I) reads CODE and lands
;                          on I.
;   TWO-DOORS              at a forward boundary I above FLOOR, the reverse
;                          reading answers exactly when the forward unit
;                          ending at I is a row of Table 3-7, and then
;                          answers that unit's character and start; where
;                          the unit is a U+FFFD for a maximal subpart it
;                          answers NIL.

(in-package "ACL2")

(include-book "roundtrip")

(local (include-book "arithmetic/top-with-meta" :dir :system))

(in-theory (disable utf8-next-local decode-step-spec spec-step-width))

(defthm utf8-next-octet-range
  (implies (utf8-next buf i k lo hi end)
           (and (<= lo (octet buf (+ i k)))
                (<= (octet buf (+ i k)) hi)
                (< (+ i k) end)))
  :hints (("Goal" :in-theory (enable utf8-next)))
  :rule-classes :forward-chaining)

(defun cont-p (x)
  (declare (xargs :guard t))
  (and (natp x) (<= #x80 x) (<= x #xBF)))

(defun boundaryp (buf i end p)
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp end) (natp p)
                              (<= end (len buf)))
                  :measure (nfix (- end i))
                  :hints (("Goal" :in-theory (union-theories
                                              '(o-p o-finp nfix natp)
                                              (theory 'minimal-theory))
                           :use ((:instance utf8-width-measure))))))
  (if (and (natp i) (natp end) (< i end) (< i p))
      (boundaryp buf (+ i (utf8-width buf i end)) end p)
    (equal i p)))

(defun unit-before (buf i end p)
  "The start of the forward unit that ends at P, walking from I; NIL if
   no unit ends there."
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp end) (natp p)
                              (<= end (len buf)))
                  :measure (nfix (- end i))
                  :hints (("Goal" :in-theory (union-theories
                                              '(o-p o-finp nfix natp)
                                              (theory 'minimal-theory))
                           :use ((:instance utf8-width-measure))))))
  (if (and (natp i) (natp end) (< i end) (< i p))
      (if (equal (+ i (utf8-width buf i end)) p)
          i
        (unit-before buf (+ i (utf8-width buf i end)) end p))
    nil))

; ------------------------------------------------------------- the units

(defthm continuation-inside-unit
  ;; every octet after the first of a forward unit is a continuation octet
  (implies (and (natp i) (natp end) (< i end) (natp k) (<= 1 k)
                (< k (utf8-width buf i end)))
           (cont-p (octet buf (+ i k))))
  :hints (("Goal" :in-theory (e/d (utf8-width utf8-next) (mv-nth-1-utf8-decode octet))
           :cases ((equal k 1) (equal k 2) (equal k 3)))))

(defthm boundaryp-at-most
  (implies (and (boundaryp buf i end p) (natp i))
           (<= i p))
  :rule-classes :forward-chaining)

(defthm non-continuation-is-boundary
  (implies (and (natp f) (natp p) (natp end) (<= f p) (< p end)
                (not (cont-p (octet buf p))))
           (boundaryp buf f end p))
  :hints (("Goal" :induct (boundaryp buf f end p)
           :in-theory (disable continuation-inside-unit cont-p octet))
          ("Subgoal *1/1" :use ((:instance continuation-inside-unit
                                           (i f) (k (- p f)))))))

; ------------------------------------------------------------- order of units

(defthm boundaryp-step
  (implies (and (boundaryp buf i end p) (natp i) (natp end) (< i end) (< i p))
           (boundaryp buf (+ i (utf8-width buf i end)) end p)))

(defthm boundaryp-from-later-boundary
  ;; the forward reading from F passes every boundary below P on its way
  (implies (and (boundaryp buf f end a) (boundaryp buf f end b)
                (natp f) (natp a) (natp b) (< a b))
           (boundaryp buf a end b))
  :hints (("Goal" :induct (boundaryp buf f end a))))

(defthm boundary-unit-fits
  ;; the unit at a boundary ends at or before any later boundary
  (implies (and (boundaryp buf f end a) (boundaryp buf f end b)
                (natp f) (natp a) (natp b) (< a b))
           (and (< a end)
                (<= (+ a (utf8-width buf a end)) b)))
  :hints (("Goal" :use (boundaryp-from-later-boundary
                        (:instance boundaryp-at-most
                                   (i (+ a (utf8-width buf a end))) (p b)))
           :in-theory (disable boundaryp-from-later-boundary boundaryp-at-most)
           :expand ((boundaryp buf a end b)))))

(defthm unit-before-props
  (implies (and (boundaryp buf f end i) (natp f) (natp end) (natp i) (< f i))
           (let ((p (unit-before buf f end i)))
             (and (natp p) (<= f p) (< p i) (< p end)
                  (boundaryp buf f end p)
                  (equal (+ p (utf8-width buf p end)) i))))
  :hints (("Goal" :induct (unit-before buf f end i))))

(defthm boundary-before-is-unit-before
  ;; the forward units are unique: a boundary whose unit ends at I is the
  ;; start of the unit before I
  (implies (and (boundaryp buf f end i) (boundaryp buf f end j)
                (natp f) (natp end) (natp i) (natp j) (< f i) (< j end)
                (equal (+ j (utf8-width buf j end)) i))
           (equal (unit-before buf f end i) j))
  :hints (("Goal" :use (unit-before-props
                        (:instance boundary-unit-fits (a j) (b (unit-before buf f end i)))
                        (:instance boundary-unit-fits (a (unit-before buf f end i)) (b j)))
           :in-theory (disable unit-before-props boundary-unit-fits unit-before))))

; ------------------------------------------------------------- the decoder

(defthm bytes-from-open
  (implies (and (natp j) (natp e) (< j e))
           (equal (bytes-from buf j e)
                  (cons (nth j buf) (bytes-from buf (+ 1 j) e)))))

(defthm bytes-from-empty-here
  (implies (not (< j e))
           (equal (bytes-from buf j e) nil)))

(in-theory (disable bytes-from))

(defthm row-prefix-free-1-4
  ;; no proper prefix of a row of Table 3-7 is a row
  (and (implies (wf-char-p (list a b)) (not (wf-char-p (list a))))
       (implies (wf-char-p (list a b c))
                (and (not (wf-char-p (list a))) (not (wf-char-p (list a b)))))
       (implies (wf-char-p (list a b c d))
                (and (not (wf-char-p (list a))) (not (wf-char-p (list a b)))
                     (not (wf-char-p (list a b c)))))))

(defthm wf-char-len-of-row
  (implies (and (true-listp x) (wf-char-p x))
           (equal (wf-char-len x) (len x)))
  :hints (("Goal" :in-theory (e/d (wf-char-len) (wf-char-p-1 wf-char-p-2 wf-char-p-3
                                                 wf-char-p-4 row-prefix-free-1-4))
           :do-not-induct t
           :cases ((equal (len x) 1) (equal (len x) 2) (equal (len x) 3) (equal (len x) 4))
           :use ((:instance row-prefix-free-1-4 (a (car x)) (b (cadr x)) (c (caddr x))
                            (d (cadddr x)))
                 (:instance list-of-parts)))))

(defthm true-listp-bytes-from
  (true-listp (bytes-from buf i end)))

(defthm spec-step-when-row
  (implies (and (consp l) (posp n) (equal (wf-char-len l) n))
           (equal (spec-step l) (mv (scalar-of (take n l)) n)))
  :hints (("Goal" :in-theory (disable scalar-of))))

(defthm decode-row-anywhere
  ;; a row of Table 3-7 at J decodes to its scalar value at its length,
  ;; whatever END past it
  (implies (and (byte-listp buf) (natp j) (natp e) (member n '(1 2 3 4))
                (<= (+ j n) e) (<= e (len buf))
                (wf-char-p (bytes-from buf j (+ j n))))
           (equal (utf8-decode buf j e)
                  (mv (scalar-of (bytes-from buf j (+ j n))) n)))
  :hints (("Goal" :in-theory (disable utf8-decode take-of-bytes-from spec-step
                                      wf-char-len-of-prefix wf-char-len-of-row
                                      decode-step-spec bytes-from-open scalar-of
                                      wf-char-p-1 wf-char-p-2 wf-char-p-3 wf-char-p-4)
           :do-not-induct t
           :use ((:instance decode-step-spec (i j) (end e))
                 (:instance take-of-bytes-from (i j) (end e))
                 (:instance wf-char-len-of-row (x (bytes-from buf j (+ j n))))
                 (:instance wf-char-len-of-prefix (l (bytes-from buf j e)))
                 (:instance spec-step-when-row (l (bytes-from buf j e)))))))

(defthm decode-full-width-is-row
  (implies (and (byte-listp buf) (natp j) (natp e) (< j e) (<= e (len buf))
                (equal (utf8-width buf j e) (utf8-lead-length (octet buf j))))
           (wf-char-p (bytes-from buf j (+ j (utf8-lead-length (octet buf j))))))
  :hints (("Goal" :in-theory (e/d (utf8-width utf8-next) (mv-nth-1-utf8-decode))
           :do-not-induct t
           :cases ((< (octet buf j) #x80) (< (octet buf j) #xC2) (< (octet buf j) #xE0)
                   (< (octet buf j) #xF0) (< (octet buf j) #xF5)))))

(defthm decode-full-width-is-row-to-end
  (implies (and (byte-listp buf) (natp j) (natp e) (< j e) (<= e (len buf))
                (equal (utf8-width buf j e) (- e j))
                (equal (utf8-lead-length (octet buf j)) (- e j)))
           (wf-char-p (bytes-from buf j e)))
  :hints (("Goal" :use decode-full-width-is-row
           :in-theory (disable decode-full-width-is-row utf8-lead-length))))

(defthm lead-length-of-row
  (implies (and (natp p) (member n '(1 2 3 4))
                (wf-char-p (bytes-from buf p (+ p n))))
           (equal (utf8-lead-length (octet buf p)) (if (equal n 1) 0 n)))
  :hints (("Goal" :cases ((equal n 1) (equal n 2) (equal n 3) (equal n 4)))))

(defthm utf8-lead-length-values
  (or (equal (utf8-lead-length x) 0) (equal (utf8-lead-length x) 2)
      (equal (utf8-lead-length x) 3) (equal (utf8-lead-length x) 4))
  :rule-classes ((:forward-chaining :trigger-terms ((utf8-lead-length x)))))

(defthm decode-full-width-any-end
  ;; a decoding as long as its lead octet announces reads the same for any
  ;; larger END
  (implies (and (byte-listp buf) (natp j) (natp e1) (natp e2) (< j e1) (<= e1 e2)
                (<= e2 (len buf))
                (equal (utf8-width buf j e1) (utf8-lead-length (octet buf j))))
           (equal (utf8-decode buf j e2) (utf8-decode buf j e1)))
  :rule-classes nil
  :hints (("Goal" :in-theory (disable utf8-decode decode-row-anywhere
                                      decode-full-width-is-row utf8-lead-length
                                      bytes-from-open wf-char-p-1 wf-char-p-2
                                      wf-char-p-3 wf-char-p-4 scalar-of)
           :do-not-induct t
           :use ((:instance utf8-lead-length-values (x (octet buf j)))
                 (:instance decode-full-width-is-row (e e1))
                 (:instance decode-row-anywhere (e e1) (n (utf8-lead-length (octet buf j))))
                 (:instance decode-row-anywhere (e e2) (n (utf8-lead-length (octet buf j))))
                 (:instance utf8-width-bounds (i j) (end e1))))))

; ------------------------------------------------------------- the reverse

(defun cont-mask-check (n)
  (declare (xargs :guard (natp n)))
  (if (zp n)
      t
    (and (equal (equal (logand (1- n) #xC0) #x80) (cont-p (1- n)))
         (cont-mask-check (1- n)))))

(defthm cont-mask-check-implies
  (implies (and (cont-mask-check n) (natp n) (natp x) (< x n))
           (equal (equal (logand x #xC0) #x80) (cont-p x)))
  :hints (("Goal" :in-theory (disable cont-p))))

(defthm cont-mask-is-cont-p
  ;; %UTF8-CHAR-BEFORE's (= (LOGAND B #xC0) #x80) is "B is 80..BF", for
  ;; every octet (checked for all 256)
  (implies (and (natp x) (< x 256))
           (equal (equal (logand x #xC0) #x80) (cont-p x)))
  :hints (("Goal" :use ((:instance cont-mask-check-implies (n 256))))))

(defthm octet-byte
  (implies (and (byte-listp buf) (natp k) (< k (len buf)))
           (and (natp (octet buf k)) (< (octet buf k) 256)))
  :hints (("Goal" :in-theory (enable octet))))

(defun all-cont-between (buf p j)
  "Every octet in (P, J] is a continuation octet."
  (declare (xargs :measure (nfix (- j p))))
  (if (and (natp p) (natp j) (< p j))
      (and (cont-p (octet buf j)) (all-cont-between buf p (1- j)))
    t))

(defthm back-over-stops-at-lead
  (implies (and (byte-listp buf) (< i (+ 1 (len buf)))
                (natp i) (natp j) (natp p) (natp floor) (<= floor p) (<= p j) (< j i)
                (<= (- i p) 4)
                (all-cont-between buf p j)
                (not (cont-p (octet buf p))))
           (equal (utf8-back-over buf i j floor) p))
  :hints (("Goal" :induct (utf8-back-over buf i j floor)
           :in-theory (disable cont-p))))

(defthm row-trailing-octets-1
  (implies (and (natp p) (wf-char-p (bytes-from buf p (+ 1 p))))
           (and (all-cont-between buf p p)
                (not (cont-p (octet buf p)))
                (< (octet buf p) #x80)))
  :hints (("Goal" :in-theory (e/d (octet) (nth))
           :expand ( (all-cont-between buf p p)))))

(defthm row-trailing-octets-2
  (implies (and (natp p) (wf-char-p (bytes-from buf p (+ 2 p))))
           (and (all-cont-between buf p (+ 1 p))
                (not (cont-p (octet buf p)))
                (cont-p (octet buf (+ 1 p)))))
  :hints (("Goal" :in-theory (e/d (octet) (nth))
           :expand ((all-cont-between buf p (+ 1 p)) (all-cont-between buf p p)))))

(defthm row-trailing-octets-3
  (implies (and (natp p) (wf-char-p (bytes-from buf p (+ 3 p))))
           (and (all-cont-between buf p (+ 2 p))
                (not (cont-p (octet buf p)))
                (cont-p (octet buf (+ 2 p)))))
  :hints (("Goal" :in-theory (e/d (octet) (nth))
           :expand ((all-cont-between buf p (+ 2 p)) (all-cont-between buf p (+ 1 p)) (all-cont-between buf p p)))))

(defthm row-trailing-octets-4
  (implies (and (natp p) (wf-char-p (bytes-from buf p (+ 4 p))))
           (and (all-cont-between buf p (+ 3 p))
                (not (cont-p (octet buf p)))
                (cont-p (octet buf (+ 3 p)))))
  :hints (("Goal" :in-theory (e/d (octet) (nth))
           :expand ((all-cont-between buf p (+ 3 p)) (all-cont-between buf p (+ 2 p)) (all-cont-between buf p (+ 1 p)) (all-cont-between buf p p)))))

(defthm row-trailing-octets
  (implies (and (natp p) (member n '(1 2 3 4))
                (wf-char-p (bytes-from buf p (+ p n))))
           (and (all-cont-between buf p (+ p n -1))
                (not (cont-p (octet buf p)))
                (implies (< 1 n) (cont-p (octet buf (+ p n -1))))
                (implies (equal n 1) (< (octet buf p) #x80))))
  :hints (("Goal" :cases ((equal n 1) (equal n 2) (equal n 3) (equal n 4))
           :in-theory (disable cont-p octet all-cont-between))))

(defthm decode-ascii-here
  (implies (and (natp i) (natp end) (< i end) (< (octet buf i) #x80))
           (equal (utf8-decode buf i end) (mv (octet buf i) 1))))

(defthm char-before-of-row
  ;; COMPLETENESS: a row of Table 3-7 ending at I, starting at or above
  ;; FLOOR, is read backwards as the forward decoder reads it
  (implies (and (byte-listp buf) (natp p) (natp i) (natp floor)
                (<= floor p) (< p i) (<= (- i p) 4) (<= i (len buf))
                (wf-char-p (bytes-from buf p i)))
           (equal (utf8-char-before buf i floor)
                  (mv (mv-nth 0 (utf8-decode buf p i)) p)))
  :hints (("Goal" :in-theory (e/d ()
                                  (utf8-decode cont-p row-trailing-octets mv-nth-1-utf8-decode
                                      decode-row-anywhere lead-length-of-row
                                      bytes-from-open wf-char-p-1 wf-char-p-2
                                      wf-char-p-3 wf-char-p-4))
           :do-not-induct t
           :cases ((equal p (- i 1)))
           :use ((:instance row-trailing-octets (n (- i p)))
                 (:instance decode-row-anywhere (j p) (e i) (n (- i p)))
                 (:instance lead-length-of-row (n (- i p)))
                 (:instance back-over-stops-at-lead (j (- i 1)))
                 (:instance mv-nth-1-utf8-decode (i p) (end i))))))

(defthm lead-octet-not-cont
  (implies (and (natp x) (member (utf8-lead-length x) '(2 3 4)))
           (not (cont-p x))))

(defthm nth-of-byte-list-facts
  (implies (and (byte-listp buf) (natp k) (< k (len buf)))
           (and (integerp (nth k buf)) (<= 0 (nth k buf)) (< (nth k buf) 256)))
  :hints (("Goal" :use byte-listp-nth)))

(defthm utf8-decode-pair
  (equal (utf8-decode buf i end)
         (list (mv-nth 0 (utf8-decode buf i end)) (utf8-width buf i end)))
  :rule-classes nil
  :hints (("Goal" :in-theory (e/d (utf8-width) (mv-nth-1-utf8-decode decoded-char
                                                 binary-logior)))))

(defthm char-before-local
  ;; what the reverse reading's answer is, before any forward reading:
  ;; J in [FLOOR, I), the octets [J, I) a row, the decoder at J reading
  ;; CODE up to I, as long as J's lead octet announces (or one ASCII octet)
  (implies (and (byte-listp buf) (natp i) (natp floor)
                (< floor i) (<= i (len buf))
                (mv-nth 1 (utf8-char-before buf i floor)))
           (let ((code (mv-nth 0 (utf8-char-before buf i floor)))
                 (j (mv-nth 1 (utf8-char-before buf i floor))))
             (and (natp j) (<= floor j) (< j i)
                  (wf-char-p (bytes-from buf j i))
                  (not (cont-p (octet buf j)))
                  (equal (utf8-decode buf j i) (mv code (- i j)))
                  (or (and (equal (- i j) 1) (< (octet buf j) #x80))
                      (equal (utf8-width buf j i) (utf8-lead-length (octet buf j)))))))
  :hints (("Goal" :in-theory (disable utf8-decode cont-p decode-full-width-is-row
                                      decode-full-width-is-row-to-end
                                      bytes-from-open
                                      wf-char-p-2 wf-char-p-3 wf-char-p-4
                                      lead-octet-not-cont)
           :do-not-induct t
           :use ((:instance bytes-from-open (j (- i 1)) (e i))
                 (:instance nth-of-byte-list-facts (k (- i 1)))
                 (:instance lead-octet-not-cont
                            (x (octet buf (utf8-back-over buf i (- i 1) floor))))
                 (:instance decode-full-width-is-row-to-end
                            (j (utf8-back-over buf i (- i 1) floor)) (e i))
                 (:instance mv-nth-1-utf8-decode
                            (i (utf8-back-over buf i (- i 1) floor)) (end i))
                 (:instance utf8-decode-pair
                            (i (utf8-back-over buf i (- i 1) floor)) (end i))))))

(defthm lift-to-forward
  (implies (and (byte-listp buf) (natp i) (natp floor) (natp end) (natp j)
                (<= floor j) (< j i) (<= i end) (<= end (len buf))
                (not (cont-p (octet buf j)))
                (equal (utf8-decode buf j i) (mv code (- i j)))
                (or (and (equal (- i j) 1) (< (octet buf j) #x80))
                    (equal (utf8-width buf j i) (utf8-lead-length (octet buf j)))))
           (and (boundaryp buf floor end j)
                (equal (utf8-decode buf j end) (mv code (- i j)))))
  :hints (("Goal" :in-theory (disable utf8-decode cont-p non-continuation-is-boundary
                                      decode-ascii-here)
           :do-not-induct t
           :cases ((equal j (- i 1)))
           :use ((:instance non-continuation-is-boundary (f floor) (p j))
                 (:instance decode-full-width-any-end (e1 i) (e2 end))
                 (:instance decode-ascii-here (i j) (end end))
                 (:instance decode-ascii-here (i j) (end i))
                 (:instance mv-nth-1-utf8-decode (i j) (end i))))))

(defthm char-before-sound
  ;; SOUNDNESS: where the reverse reading answers (CODE, J), J is a forward
  ;; boundary from FLOOR, the octets [J, I) are a row of Table 3-7, and the
  ;; forward step from J, to any END at or past I, reads CODE and lands on I
  (implies (and (byte-listp buf) (natp i) (natp floor) (natp end)
                (< floor i) (<= i end) (<= end (len buf))
                (mv-nth 1 (utf8-char-before buf i floor)))
           (let ((code (mv-nth 0 (utf8-char-before buf i floor)))
                 (j (mv-nth 1 (utf8-char-before buf i floor))))
             (and (natp j) (<= floor j) (< j i)
                  (boundaryp buf floor end j)
                  (wf-char-p (bytes-from buf j i))
                  (equal (utf8-decode buf j end) (mv code (- i j))))))
  :hints (("Goal" :in-theory (theory 'minimal-theory)
           :use (char-before-local
                 (:instance lift-to-forward
                            (j (mv-nth 1 (utf8-char-before buf i floor)))
                            (code (mv-nth 0 (utf8-char-before buf i floor))))))))

(defthm char-before-shape
  (and (equal (utf8-char-before buf i floor)
              (list (mv-nth 0 (utf8-char-before buf i floor))
                    (mv-nth 1 (utf8-char-before buf i floor))))
       (implies (not (mv-nth 1 (utf8-char-before buf i floor)))
                (not (mv-nth 0 (utf8-char-before buf i floor)))))
  :rule-classes nil
  :hints (("Goal" :in-theory (disable utf8-decode))))

(defthm unit-before-of-answer
  (implies (and (natp i) (natp floor) (natp end) (natp j) (< floor i) (<= i end)
                (<= floor j) (< j i)
                (boundaryp buf floor end i) (boundaryp buf floor end j)
                (equal (utf8-decode buf j end) (list code (- i j))))
           (equal (unit-before buf floor end i) j))
  :hints (("Goal" :in-theory (disable utf8-decode boundary-before-is-unit-before
                                      mv-nth-1-utf8-decode)
           :do-not-induct t
           :use ((:instance boundary-before-is-unit-before (f floor))
                 (:instance mv-nth-1-utf8-decode (i j))))))

(defthm two-doors-answer
  (implies (and (byte-listp buf) (natp i) (natp floor) (natp end)
                (< floor i) (<= i end) (<= end (len buf))
                (boundaryp buf floor end i)
                (mv-nth 1 (utf8-char-before buf i floor)))
           (let ((p (unit-before buf floor end i)))
             (and (equal (mv-nth 1 (utf8-char-before buf i floor)) p)
                  (wf-char-p (bytes-from buf p i))
                  (equal (mv-nth 0 (utf8-char-before buf i floor))
                         (mv-nth 0 (utf8-decode buf p end))))))
  :hints (("Goal" :in-theory (theory 'minimal-theory)
           :use (char-before-sound
                 (:instance unit-before-of-answer
                            (j (mv-nth 1 (utf8-char-before buf i floor)))
                            (code (mv-nth 0 (utf8-char-before buf i floor))))))))

(defthm two-doors-must-answer
  (implies (and (byte-listp buf) (natp i) (natp floor) (natp end)
                (< floor i) (<= i end) (<= end (len buf))
                (boundaryp buf floor end i)
                (wf-char-p (bytes-from buf (unit-before buf floor end i) i)))
           (mv-nth 1 (utf8-char-before buf i floor)))
  :hints (("Goal" :in-theory (disable utf8-decode utf8-char-before char-before-of-row
                                      unit-before-props unit-before)
           :do-not-induct t
           :use ((:instance unit-before-props (f floor))
                 (:instance char-before-of-row (p (unit-before buf floor end i)))
                 (:instance utf8-width-bounds (i (unit-before buf floor end i)))))))

(defthm two-doors
  ;; THE TWO-DOOR PROPERTY. At a place I the forward reading from FLOOR
  ;; stops at (above FLOOR, at or below END), with P the start of the
  ;; forward unit that ends at I: the reverse reading answers that unit's
  ;; character and P when the unit's octets are a row of Table 3-7, and
  ;; NIL when they are not (the unit is then a U+FFFD for a maximal
  ;; subpart). It never answers anything else.
  (implies (and (byte-listp buf) (natp i) (natp floor) (natp end)
                (< floor i) (<= i end) (<= end (len buf))
                (boundaryp buf floor end i))
           (let ((p (unit-before buf floor end i)))
             (equal (utf8-char-before buf i floor)
                    (if (wf-char-p (bytes-from buf p i))
                        (mv (mv-nth 0 (utf8-decode buf p end)) p)
                      (mv nil nil)))))
  :hints (("Goal" :in-theory (union-theories '(mv-nth)
                                             (theory 'minimal-theory))
           :use (char-before-shape two-doors-answer two-doors-must-answer))))

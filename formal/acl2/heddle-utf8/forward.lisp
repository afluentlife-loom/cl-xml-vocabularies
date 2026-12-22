; formal/acl2/heddle-utf8/forward.lisp — the forward decoder against the
; specification (H1).
;
;   DECODE-STEP-SPEC   one step of %UTF8-DECODE at I (below END) is the
;                      specification's step at that offset: the scalar value
;                      of the minimal well-formed subsequence there (Table
;                      3-7 / Table 3-6), or, at an unconvertible offset
;                      (D93a), U+FFFD and the length of the maximal subpart
;                      (D93b).
;   DECODED-CHAR-FALLBACK-UNREACHED   the decoder asks %DECODED-CHAR only
;                      about scalar values.
;
; The step is LOCAL: it reads only the octets in [I, END), so it is the step
; at offset 0 of the octet list BYTES-FROM (I, END).

(in-package "ACL2")

(include-book "model")
(include-book "table")

; ------------------------------------------------------------- bit lemmas

(encapsulate ()
  (local (include-book "centaur/bitops/ihsext-basics" :dir :system))

  (local (defthm logior-of-ash-to-logapp-here
           (implies (unsigned-byte-p width y)
                    (equal (logior (ash x width) y)
                           (logapp width y x)))
           :hints(("Goal" :in-theory (e/d* (bitops::ihsext-inductions
                                            bitops::ihsext-recursive-redefs)
                                           (unsigned-byte-p
                                            commutativity-of-logior
                                            bitops::commutativity-2-of-logior))))))

  (local (include-book "arithmetic-5/top" :dir :system))

  (defthm logior-ash-sum
           (implies (and (natp x) (natp y) (natp n) (< y (expt 2 n)))
                    (equal (logior (ash x n) y) (+ (* x (expt 2 n)) y)))
           :hints (("Goal" :in-theory (e/d (logapp loghead unsigned-byte-p)
                                           (logior-of-ash-to-logapp-here))
                    :use ((:instance logior-of-ash-to-logapp-here (width n))))))

  (defthm logand-low-bits
    (implies (and (natp b) (member n '(7 15 31 63)))
             (equal (logand b n) (mod b (1+ n))))
    :hints (("Goal" :in-theory (enable loghead bitops::logand-with-bitmask))))

  (defthm logior-const-sum-6
    (implies (and (syntaxp (quotep c)) (natp c) (natp y)
                  (equal (mod c 64) 0) (< y 64))
             (equal (logior c y) (+ c y)))
    :hints (("Goal" :use ((:instance logior-ash-sum (x (floor c 64)) (n 6)))
             :in-theory (e/d (ash) (logior-ash-sum)))))

  (defthm logior-const-sum-12
    (implies (and (syntaxp (quotep c)) (natp c) (natp y)
                  (equal (mod c 4096) 0) (< y 4096))
             (equal (logior c y) (+ c y)))
    :hints (("Goal" :use ((:instance logior-ash-sum (x (floor c 4096)) (n 12)))
             :in-theory (e/d (ash) (logior-ash-sum)))))

  (defthm logior-const-sum-18
    (implies (and (syntaxp (quotep c)) (natp c) (natp y)
                  (equal (mod c 262144) 0) (< y 262144))
             (equal (logior c y) (+ c y)))
    :hints (("Goal" :use ((:instance logior-ash-sum (x (floor c 262144)) (n 18)))
             :in-theory (e/d (ash) (logior-ash-sum)))))

  (defthm logior-0-left
    (implies (natp y) (equal (logior 0 y) y)))

  (defthm mod-natp-bound
    (implies (and (natp x) (posp m))
             (and (natp (mod x m)) (< (mod x m) m)))
    :rule-classes ((:linear :corollary (implies (and (natp x) (posp m))
                                                (and (<= 0 (mod x m)) (< (mod x m) m))))
                   (:type-prescription :corollary (implies (and (natp x) (posp m))
                                                           (natp (mod x m))))))

  (local (in-theory (disable commutativity-of-logior bitops::commutativity-2-of-logior
                             bitops::logand-with-bitmask ash-to-floor |(logior y x)|
                             simplify-logior logior ash logand)))

  ;; The decoder's arithmetic, as the sum of the payloads Table 3-6 places.
  (defthm decode-value-2
    (implies (and (natp a) (natp b))
             (equal (logior (ash (logand a #x1F) 6) (logand b #x3F))
                    (+ (* (mod a 32) 64) (mod b 64))))
    :hints (("Goal" :use ((:instance logior-ash-sum (x (mod a 32)) (n 6) (y (mod b 64)))))))

  (defthm decode-value-3
    (implies (and (natp a) (natp b) (natp c))
             (equal (logior (ash (logand a #x0F) 12)
                            (ash (logand b #x3F) 6)
                            (logand c #x3F))
                    (+ (* (mod a 16) 4096) (* (mod b 64) 64) (mod c 64))))
    :hints (("Goal" :use ((:instance logior-ash-sum (x (mod a 16)) (n 12)
                                     (y (+ (* (mod b 64) 64) (mod c 64))))))))

  (defthm decode-value-4
    (implies (and (natp a) (natp b) (natp c) (natp d))
             (equal (logior (ash (logand a #x07) 18)
                            (ash (logand b #x3F) 12)
                            (ash (logand c #x3F) 6)
                            (logand d #x3F))
                    (+ (* (mod a 8) 262144) (* (mod b 64) 4096)
                       (* (mod c 64) 64) (mod d 64))))
    :hints (("Goal" :use ((:instance logior-ash-sum (x (mod a 8)) (n 18)
                                     (y (+ (* (mod b 64) 4096) (* (mod c 64) 64) (mod d 64))))
                          (:instance logior-ash-sum (x (mod b 64)) (n 12)
                                     (y (+ (* (mod c 64) 64) (mod d 64)))))))))

(defun spec-step (l)
  "The specification's step at the offset L starts at: (mv code octets)."
  (declare (xargs :guard (true-listp l)))
  (if (unconvertible-p l)
      (mv #xFFFD (maximal-subpart-len l))
    (let ((k (wf-char-len l)))
      (mv (scalar-of (take k l)) k))))

(encapsulate ()
  (local (include-book "arithmetic-5/top" :dir :system))
(defthm mod-of-trailing
  (implies (and (integerp b) (<= 128 b) (< b 192))
           (equal (mod b 64) (- b 128))))
(defthm mod-of-lead-2
  (implies (and (integerp b) (<= 192 b) (< b 224))
           (equal (mod b 32) (- b 192))))
(defthm mod-of-lead-3
  (implies (and (integerp b) (<= 224 b) (< b 240))
           (equal (mod b 16) (- b 224))))
(defthm mod-of-lead-4
  (implies (and (integerp b) (<= 240 b) (< b 248))
           (equal (mod b 8) (- b 240))))
(defthm mod-of-ascii
  (implies (and (natp b) (< b 128))
           (equal (mod b 128) b))))

(in-theory (disable binary-logior binary-logand ash))

(defthm core-step-4
  (implies (byte-listp (list* a b c d rest))
           (equal (utf8-decode (list* a b c d rest) 0 (+ 4 (len rest)))
                  (spec-step (list* a b c d rest))))
  :hints (("Goal" :in-theory (enable utf8-next wf-char-len)
           :cases ((< a #x80) (< a #xC2) (<= a #xDF) (equal a #xE0) (<= a #xEC)
                   (equal a #xED) (<= a #xEF) (equal a #xF0) (<= a #xF3)
                   (equal a #xF4)))))

(defthm core-step-3
  (implies (byte-listp (list a b c))
           (equal (utf8-decode (list a b c) 0 3)
                  (spec-step (list a b c))))
  :hints (("Goal" :in-theory (enable utf8-next wf-char-len)
           :cases ((< a #x80) (< a #xC2) (<= a #xDF) (equal a #xE0) (<= a #xEC)
                   (equal a #xED) (<= a #xEF) (equal a #xF0) (<= a #xF3)
                   (equal a #xF4)))))

(defthm core-step-2
  (implies (byte-listp (list a b))
           (equal (utf8-decode (list a b) 0 2)
                  (spec-step (list a b))))
  :hints (("Goal" :in-theory (enable utf8-next wf-char-len)
           :cases ((< a #x80) (< a #xC2) (<= a #xDF) (equal a #xE0) (<= a #xEC)
                   (equal a #xED) (<= a #xEF) (equal a #xF0) (<= a #xF3)
                   (equal a #xF4)))))

(defthm core-step-1
  (implies (byte-listp (list a))
           (equal (utf8-decode (list a) 0 1)
                  (spec-step (list a))))
  :hints (("Goal" :in-theory (enable utf8-next wf-char-len)
           :cases ((< a #x80) (< a #xC2) (<= a #xDF) (equal a #xE0) (<= a #xEC)
                   (equal a #xED) (<= a #xEF) (equal a #xF0) (<= a #xF3)
                   (equal a #xF4)))))

(defthm take-of-1-to-4-open
  (and (implies (consp x) (equal (take 1 x) (list (car x))))
       (implies (consp (cdr x)) (equal (take 2 x) (list (car x) (cadr x))))
       (implies (consp (cddr x)) (equal (take 3 x) (list (car x) (cadr x) (caddr x)))))
  :hints (("Goal" :in-theory (enable take))))

(defthm core-step
  (implies (and (byte-listp l) (consp l))
           (equal (utf8-decode l 0 (len l))
                  (spec-step l)))
  :hints (("Goal" :in-theory (disable utf8-decode spec-step core-step-4 core-step-3
                                      core-step-2 core-step-1)
           :cases ((consp (cdddr l)) (consp (cddr l)) (consp (cdr l)))
           :use ((:instance core-step-4 (a (car l)) (b (cadr l)) (c (caddr l))
                            (d (cadddr l)) (rest (cddddr l)))
                 (:instance core-step-3 (a (car l)) (b (cadr l)) (c (caddr l)))
                 (:instance core-step-2 (a (car l)) (b (cadr l)))
                 (:instance core-step-1 (a (car l)))))))

; ------------------------------------------------------------- locality

(defun bytes-from (buf i end)
  "The octets BUF[I, END), as a list."
  (declare (xargs :guard (and (true-listp buf) (natp i) (natp end))
                  :measure (nfix (- end i))))
  (if (and (natp i) (natp end) (< i end))
      (cons (nth i buf) (bytes-from buf (1+ i) end))
    nil))

(defthm len-bytes-from
  (implies (and (natp i) (natp end))
           (equal (len (bytes-from buf i end)) (nfix (- end i)))))

(defun nth-bytes-from-ind (k i end)
  (declare (xargs :measure (nfix k)))
  (if (and (posp k) (natp i))
      (nth-bytes-from-ind (1- k) (1+ i) end)
    (list k i end)))

(defthm nth-bytes-from
  (implies (and (natp i) (natp k) (natp end) (< (+ i k) end))
           (equal (nth k (bytes-from buf i end)) (nth (+ i k) buf)))
  :hints (("Goal" :induct (nth-bytes-from-ind k i end)
           :expand ((bytes-from buf i end)))))

(defthm byte-listp-nth
  (implies (and (byte-listp buf) (natp k) (< k (len buf)))
           (and (natp (nth k buf)) (< (nth k buf) 256))))

(defthm byte-listp-bytes-from
  (implies (and (byte-listp buf) (natp i) (natp end) (<= end (len buf)))
           (byte-listp (bytes-from buf i end))))

(defthm consp-bytes-from
  (equal (consp (bytes-from buf i end))
         (and (natp i) (natp end) (< i end))))

(defthm utf8-next-local
  (implies (and (syntaxp (not (equal i ''0)))
                (natp i) (natp end) (< i end) (natp k))
           (equal (utf8-next buf i k lo hi end)
                  (utf8-next (bytes-from buf i end) 0 k lo hi (- end i))))
  :hints (("Goal" :in-theory (enable utf8-next))))

(defthm utf8-decode-local
  (implies (and (natp i) (natp end) (< i end))
           (equal (utf8-decode buf i end)
                  (utf8-decode (bytes-from buf i end) 0 (- end i))))
  :rule-classes nil
  :hints (("Goal" :in-theory (disable bytes-from)
           :use ((:instance nth-bytes-from (k 0))))))

(defthm decode-step-spec
  ;; THE STEP: heddle's decoder at I (below END) is the specification's
  ;; step at that offset.
  (implies (and (byte-listp buf) (natp i) (natp end) (< i end)
                (<= end (len buf)))
           (equal (utf8-decode buf i end)
                  (spec-step (bytes-from buf i end))))
  :hints (("Goal" :in-theory (disable utf8-decode spec-step bytes-from)
           :use (utf8-decode-local
                 (:instance core-step (l (bytes-from buf i end)))))))

; ------------------------------------------------------------- the whole range

(defun utf8-reading (buf i end)
  "The forward reading of BUF[I, END) every heddle walk makes: (code .
   width) for each step of the decoder, I stepping by the width."
  (declare (xargs :guard (and (byte-listp buf) (natp i) (natp end)
                              (<= end (len buf)))
                  :measure (nfix (- end i))
                  :hints (("Goal" :in-theory (union-theories
                                              '(o-p o-finp nfix natp mv-nth-1-utf8-decode)
                                              (theory 'minimal-theory))
                           :use ((:instance utf8-width-measure))))))
  (if (and (natp i) (natp end) (< i end))
      (mv-let (code width) (utf8-decode buf i end)
        (cons (cons code width) (utf8-reading buf (+ i width) end)))
    nil))

(defthm nthcdr-bytes-from
  (implies (and (natp i) (natp w) (natp end) (<= (+ i w) end))
           (equal (nthcdr w (bytes-from buf i end))
                  (bytes-from buf (+ i w) end)))
  :hints (("Goal" :induct (nth-bytes-from-ind w i end)
           :expand ((bytes-from buf i end)))))

(defthm convert-open
  (implies (consp l)
           (equal (convert l)
                  (cons (cons (mv-nth 0 (spec-step l)) (mv-nth 1 (spec-step l)))
                        (convert (nthcdr (mv-nth 1 (spec-step l)) l)))))
  :rule-classes nil
  :hints (("Goal" :in-theory (disable unconvertible-p-is-no-row)
           :use (unconvertible-p-is-no-row
                 wf-char-len-correct)
           :expand ((convert l)))))

(defthm spec-step-width
  (implies (and (byte-listp buf) (natp i) (natp end) (< i end) (<= end (len buf)))
           (equal (mv-nth 1 (spec-step (bytes-from buf i end)))
                  (utf8-width buf i end)))
  :hints (("Goal" :in-theory (disable spec-step bytes-from utf8-decode
                                      mv-nth-1-utf8-decode)
           :use (decode-step-spec mv-nth-1-utf8-decode))))

(defthm convert-of-atom
  (implies (not (consp l)) (equal (convert l) nil)))

(defthm utf8-reading-is-convert
  ;; THE WHOLE RANGE: heddle's forward reading of BUF[I, END) is the
  ;; conversion 3.9.6 describes, pair for pair (code and octets consumed).
  (implies (and (byte-listp buf) (natp i) (natp end) (<= end (len buf)))
           (equal (utf8-reading buf i end)
                  (convert (bytes-from buf i end))))
  :hints (("Goal" :induct (utf8-reading buf i end)
           :in-theory (disable spec-step convert bytes-from utf8-decode))
          ("Subgoal *1/1" :use (decode-step-spec
                                (:instance convert-open (l (bytes-from buf i end)))))))

; formal/acl2/heddle-utf8/roundtrip.lisp — the round trip (H2).
;
;   ENCODE-SCALAR-WELL-FORMED   Table 3-6's encoding of every scalar value is
;                               a row of Table 3-7 (no shorter prefix of it
;                               is one), whose Table 3-6 value is the scalar.
;   ROUNDTRIP                   heddle's decoder, at I, over the encoding of
;                               any scalar value V placed at I, reads V with
;                               width the encoding's length (1 to 4),
;                               whatever octets follow.
;   WF-CHAR-SCALAR              a row of Table 3-7 never has a surrogate's or
;                               a value past 10FFFF: so %DECODED-CHAR, asked
;                               only of rows, never falls back to U+FFFD.
;
; HOW: ROUNDTRIP-CHECKED-ALL is a theorem about one ground term, ACL2
; evaluating the check for each of the 1,114,112 code points below 110000
; (the 2,048 surrogates checked to be excluded); ROUNDTRIP-CHECK-ALL-IMPLIES
; (by induction) turns it into the statement for every V. This is proof by
; exhaustion inside the logic: the evaluation is ACL2's, of the definitions
; here (guard-verified, so their compiled Common Lisp).

(in-package "ACL2")

(include-book "forward")

(defun roundtrip-ok (v)
  (declare (xargs :guard (natp v)))
  (if (scalar-value-p v)
      (let ((e (encode-scalar v)))
        (and (byte-listp e)
             (consp e)
             (<= (len e) 4)
             (wf-char-p e)
             (equal (wf-char-len e) (len e))
             (equal (scalar-of e) v)))
    t))

(defun roundtrip-check (n)
  (declare (xargs :guard (natp n)))
  (if (zp n)
      t
    (and (roundtrip-ok (1- n))
         (roundtrip-check (1- n)))))

(defthm roundtrip-check-implies
  (implies (and (roundtrip-check n) (natp n) (natp v) (< v n))
           (roundtrip-ok v))
  :hints (("Goal" :in-theory (disable roundtrip-ok))))

(defthm roundtrip-checked-all
  (roundtrip-check #x110000))

(in-theory (disable roundtrip-check (:executable-counterpart roundtrip-check)))

(defthm encode-scalar-well-formed
  (implies (scalar-value-p v)
           (and (byte-listp (encode-scalar v))
                (consp (encode-scalar v))
                (<= (len (encode-scalar v)) 4)
                (wf-char-p (encode-scalar v))
                (equal (wf-char-len (encode-scalar v)) (len (encode-scalar v)))
                (equal (scalar-of (encode-scalar v)) v)))
  :hints (("Goal" :use ((:instance roundtrip-check-implies (n #x110000)))
           :in-theory (disable encode-scalar scalar-value-p roundtrip-check-implies))))

; ------------------------------------------------------------- in a buffer

(defthm bytes-from-empty
  (implies (not (and (natp i) (natp end) (< i end)))
           (equal (bytes-from buf i end) nil)))

(defthm take-of-bytes-from
  (implies (and (natp i) (natp n) (natp end) (<= (+ i n) end))
           (equal (take n (bytes-from buf i end))
                  (bytes-from buf i (+ i n))))
  :hints (("Goal" :induct (nth-bytes-from-ind n i end)
           :in-theory (enable take)
           :expand ((bytes-from buf i end) (bytes-from buf i (+ i n))))))

(defthm wf-char-len-of-prefix
  ;; a row at the front of L, no shorter prefix of it a row, is L's
  ;; minimal well-formed subsequence
  (implies (and (member n '(1 2 3 4)) (<= n (len l))
                (equal (wf-char-len (take n l)) n))
           (equal (wf-char-len l) n))
  :hints (("Goal" :in-theory (e/d (wf-char-len)
                                  (take-of-1-to-4-open wf-char-p-1 wf-char-p-2
                                   wf-char-p-3 wf-char-p-4))
           :do-not-induct t
           :cases ((equal n 1) (equal n 2) (equal n 3) (equal n 4)))))

(defthm roundtrip
  (implies (and (scalar-value-p v)
                (byte-listp buf) (natp i) (natp end) (<= end (len buf))
                (<= (+ i (len (encode-scalar v))) end)
                (equal (bytes-from buf i (+ i (len (encode-scalar v))))
                       (encode-scalar v)))
           (equal (utf8-decode buf i end)
                  (mv v (len (encode-scalar v)))))
  :hints (("Goal" :in-theory (disable utf8-decode encode-scalar scalar-value-p
                                      bytes-from take-of-bytes-from
                                      encode-scalar-well-formed)
           :use (encode-scalar-well-formed
                 decode-step-spec
                 (:instance take-of-bytes-from (n (len (encode-scalar v))))
                 (:instance wf-char-len-of-prefix (n (len (encode-scalar v)))
                            (l (bytes-from buf i end)))))))

(defthm wf-char-scalar-1
  (implies (wf-char-p (list a))
           (scalar-value-p (scalar-of (list a))))
  :hints (("Goal" :cases ((< a #x80) (< a #xC2) (<= a #xDF) (equal a #xE0) (<= a #xEC)
                   (equal a #xED) (<= a #xEF) (equal a #xF0) (<= a #xF3)
                   (equal a #xF4)))))

(defthm wf-char-scalar-2
  (implies (wf-char-p (list a b))
           (scalar-value-p (scalar-of (list a b))))
  :hints (("Goal" :cases ((< a #x80) (< a #xC2) (<= a #xDF) (equal a #xE0) (<= a #xEC)
                   (equal a #xED) (<= a #xEF) (equal a #xF0) (<= a #xF3)
                   (equal a #xF4)))))

(defthm wf-char-scalar-3
  (implies (wf-char-p (list a b c))
           (scalar-value-p (scalar-of (list a b c))))
  :hints (("Goal" :cases ((< a #x80) (< a #xC2) (<= a #xDF) (equal a #xE0) (<= a #xEC)
                   (equal a #xED) (<= a #xEF) (equal a #xF0) (<= a #xF3)
                   (equal a #xF4)))))

(defthm wf-char-scalar-4
  (implies (wf-char-p (list a b c d))
           (scalar-value-p (scalar-of (list a b c d))))
  :hints (("Goal" :cases ((< a #x80) (< a #xC2) (<= a #xDF) (equal a #xE0) (<= a #xEC)
                   (equal a #xED) (<= a #xEF) (equal a #xF0) (<= a #xF3)
                   (equal a #xF4)))))

(defthm list-of-parts
  (and (implies (and (true-listp x) (equal (len x) 1)) (equal (list (car x)) x))
       (implies (and (true-listp x) (equal (len x) 2)) (equal (list (car x) (cadr x)) x))
       (implies (and (true-listp x) (equal (len x) 3))
                (equal (list (car x) (cadr x) (caddr x)) x))
       (implies (and (true-listp x) (equal (len x) 4))
                (equal (list (car x) (cadr x) (caddr x) (cadddr x)) x))))

(defthm wf-char-scalar
  (implies (and (true-listp x) (wf-char-p x))
           (scalar-value-p (scalar-of x)))
  :hints (("Goal" :do-not-induct t
           :in-theory (disable scalar-of scalar-value-p wf-char-p wf-char-p-1 wf-char-p-2
                               wf-char-p-3 wf-char-p-4 wf-char-scalar-1
                                      wf-char-scalar-2 wf-char-scalar-3 wf-char-scalar-4)
           :cases ((equal (len x) 1) (equal (len x) 2) (equal (len x) 3) (equal (len x) 4))
           :use ((:instance wf-char-scalar-1 (a (car x)))
                 (:instance wf-char-scalar-2 (a (car x)) (b (cadr x)))
                 (:instance wf-char-scalar-3 (a (car x)) (b (cadr x)) (c (caddr x)))
                 (:instance wf-char-scalar-4 (a (car x)) (b (cadr x)) (c (caddr x))
                            (d (cadddr x)))))))
